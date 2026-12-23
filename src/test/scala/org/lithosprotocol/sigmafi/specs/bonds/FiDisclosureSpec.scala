package org.lithosprotocol.sigmafi
package specs.bonds

import io.circe.parser
import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.app.NodeJson
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, UTXO}
import org.scalatest.propspec.AnyPropSpec
import scorex.crypto.hash.Blake2b256
import sigma.Coll
import sigma.ast.ErgoTree

import scala.collection.JavaConverters._
import scala.util.Try

/**
 * zcs1 script disclosure over the six FiLive runs: every transaction a run builds is read back from its
 * signed JSON. Each FI box a transaction creates that names a script by hash (an order's borrower R6, a
 * bond's borrower R5, a lend offer's owner R4, a share mint request's owner R7, the seller R4 of a ZC sale order or ZC priced ask)
 * must have that script in the transaction itself: in variable 64 on INPUTS(0) or as an output's script (an
 * input's script does not count: the unconfirmed-transaction lookup omits input trees). Variable 64 holds
 * exactly the named scripts no output has, on INPUTS(0) only, and is absent when there are none.
 *
 * Which boxes name a script is found by scanning every output register for 32 or 64 bytes whose first 32 are
 * the hash of a script the run knows, not from the builders' list of box kinds.
 */
class FiDisclosureSpec extends AnyPropSpec with FiLiveFlows {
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

  private def hashOfTree(t: ErgoTree): Seq[Byte] = Blake2b256.hash(t.bytes).toSeq

  /**
   * The name of an output's kind, for the report only: it decides nothing. Which registers name a script is
   * decided by `scan`, from the register values alone.
   */
  private def kindOf(ctx: BlockchainContext, box: InputBox): String = {
    val m = mk(ctx)
    val bytes = box.getErgoTree.bytes.toSeq
    Seq("Order" -> Seq(m.erg.order, m.token.order), "PricedOrder" -> Seq(m.erg.pricedOrder, m.token.pricedOrder), "Bond" -> Seq(fi(ctx).ergBond, fi(ctx).tokenBond),
      "LendOffer" -> Seq(m.erg.offer, m.token.offer), "FractionalMint" -> Seq(shares(ctx).ergMint, shares(ctx).mint),
      "PricedAsk" -> Seq(marketOf(ctx, BondSpecBase.ErgBond).pricedAsk, marketOf(ctx, BondSpecBase.TokenBond).pricedAsk),
      "SaleOrder" -> Seq(marketOf(ctx, BondSpecBase.ErgBond).saleOrder, marketOf(ctx, BondSpecBase.TokenBond).saleOrder))
      .collectFirst { case (name, cs) if cs.exists(_.ergoTree.bytes.toSeq == bytes) => name }.getOrElse("other")
  }

  /** Every script this run can know: the actors', the FI and ZC contracts, and what the transaction holds. */
  private def universe(ctx: BlockchainContext, ins: Seq[ErgoTree], outs: Seq[ErgoTree]): Map[Seq[Byte], ErgoTree] = {
    val m = mk(ctx)
    val contracts = Seq(m.erg.order, m.token.order, m.erg.pricedOrder, m.token.pricedOrder, m.erg.offer, m.token.offer, m.swappedBond,
      fi(ctx).couponVault, fi(ctx).ergBond, fi(ctx).tokenBond, shares(ctx).ergMint, shares(ctx).mint,
      shares(ctx).ergVault, shares(ctx).vault, scripts(ctx).vault,
      marketOf(ctx, BondSpecBase.ErgBond).saleOrder, marketOf(ctx, BondSpecBase.TokenBond).saleOrder)
    (actors.values.map(_.tree.ergoTree) ++ contracts.map(_.ergoTree) ++ ins ++ outs).map(t => hashOfTree(t) -> t).toMap
  }

  /**
   * The registers of a box that name a script, found without the builders' own table: every register holding
   * 32 or 64 bytes whose first 32 bytes are the hash of a script in `known`. Returns (register number, hash).
   */
  private def scan(box: InputBox, known: Set[Seq[Byte]]): Seq[(Int, Seq[Byte])] =
    box.getRegisters.asScala.toSeq.zipWithIndex.flatMap { case (r, i) =>
      Try(r.getValue.asInstanceOf[Coll[Byte]].toArray).toOption.filter(a => a.length == 32 || a.length == 64)
        .map(_.take(32).toSeq).filter(known).map(h => (i + 4, h))
    }

  /** What one transaction showed: boxes naming scripts, the trees in variable 64, and the checks' counts. */
  private case class Seen(label: String, named: Seq[String], disclosed: Int, absent: Boolean)

  private def check(b: Built, ctx: BlockchainContext): Seen = {
    val json = parser.parse(b.tx.toJson(false)).fold(e => fail(e.getMessage), identity)
    val ins = json.hcursor.downField("inputs").focus.flatMap(_.asArray).get
    def keys(i: Int): Set[String] = ins(i).hcursor.downField("spendingProof").downField("extension").keys
      .map(_.toSet).getOrElse(Set.empty)
    withClue(s"${b.run}: ${b.label}: ") {
      // Variable 64 is on INPUTS(0) and on no other input.
      ins.indices.tail.foreach(i => withClue(s"input $i: ")(keys(i) should not contain "64"))
      val inTrees = b.inputs.map(_.input.getErgoTree)
      // A transaction that spends an order or a share mint request has it at INPUTS(0) (the contracts
      // require SELF there), never a wallet box.
      val m = mk(ctx)
      val selfFirst = Seq(m.erg.order, m.token.order, m.erg.pricedOrder, m.token.pricedOrder, shares(ctx).ergMint, shares(ctx).mint).map(_.ergoTree.bytes.toSeq)
      inTrees.zipWithIndex.foreach { case (t, i) => if (selfFirst.contains(t.bytes.toSeq)) i shouldBe 0 }
      val outs = b.tx.getOutputsToSpend.asScala.toSeq
      val outTrees = outs.map(_.getErgoTree)
      val disclosed = NodeJson.disclosedTrees(json)
      // Every disclosed entry parsed, and none repeats.
      val raw = keys(0).contains("64")
      disclosed.map(hashOfTree).distinct.size shouldBe disclosed.size
      val known = universe(ctx, inTrees, outTrees)
      val named = outs.flatMap(o => scan(o, known.keySet).map { case (reg, h) => (s"${kindOf(ctx, o)} R$reg", h) -> o })
      val outHashes = outTrees.map(hashOfTree).toSet
      val resolvable = outHashes ++ disclosed.map(hashOfTree)
      // The rule's reader: one lookup of this transaction finds each hash a created box names.
      named.foreach { case ((what, hash), o) =>
        withClue(s"$what of output ${outs.indexOf(o)}: ")(resolvable should contain(hash))
      }
      // The writer's rule: var 64 holds exactly the named scripts no output (change included) has, and no more.
      // An input's script does not count.
      val needed = named.map(_._1._2).distinct.filterNot(outHashes)
      disclosed.map(hashOfTree).toSet shouldBe needed.toSet
      disclosed.foreach(t => outHashes should not contain hashOfTree(t))
      if (needed.isEmpty) raw shouldBe false else raw shouldBe true
      Seen(b.label, named.map(_._1._1), disclosed.size, !raw)
    }
  }

  private def audit(runs: Set[String], run: () => Unit, ctx: BlockchainContext): Seq[Seen] = {
    run()
    failures shouldBe empty
    signedTxs.map(_.run).toSet shouldBe runs
    signedTxs.map(check(_, ctx))
  }

  private def report(name: String, seen: Seq[Seen]): Unit = {
    println(s"FIDISCLOSE|$name|txs=${seen.size}|named boxes=${seen.map(_.named.size).sum}|" +
      s"var 64 written=${seen.count(!_.absent)}|var 64 absent=${seen.count(_.absent)}|" +
      s"scripts disclosed=${seen.map(_.disclosed).sum}|by box=${seen.flatMap(_.named).groupBy(identity).map { case (k, v) => s"$k:${v.size}" }.toSeq.sorted.mkString(",")}")
    seen.filterNot(_.absent).foreach(x => println(s"FIDISCLOSE|$name|writes var 64 (${x.disclosed} script(s)): ${x.label}"))
  }

  property("cycle: every box that names a script resolves from its own transaction; var 64 only where needed") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("cycle"), () => cycleRun(h, price, mockOracle(ctx, h)), ctx)
      report("cycle", seen)
      seen.size shouldBe 9
      seen.flatMap(_.named).toSet should contain allOf ("Order R6", "Bond R5")
      // The one transaction of the six runs that writes variable 64: nothing in it is at Alice's script.
      seen.filterNot(_.absent).map(_.label) shouldBe Seq("Charlie records a breach at checkpoint 0, keeping the bounty")
    }
  }

  property("liquidate: the lend offer, the order, the fill from the offer, and every continuation") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("liquidate"), () => liquidateRun(h, price), ctx)
      report("liquidate", seen)
      seen.size shouldBe 7
      seen.flatMap(_.named).toSet should contain allOf ("Order R6", "Bond R5", "LendOffer R4")
      // The fill from the offer names Bob's script in the continuation and Alice's in the bond; Bob's
      // delivery box and Alice's principal box are outputs of it, so nothing needs disclosing.
      seen.forall(_.absent) shouldBe true
    }
  }

  property("shares: the share mint request names its owner") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("shares"), () => sharesRun(h, price), ctx)
      report("shares", seen)
      seen.size shouldBe 12
      seen.flatMap(_.named).toSet should contain allOf ("Order R6", "Bond R5", "FractionalMint R7")
      seen.forall(_.absent) shouldBe true
    }
  }

  property("sale: the ZC priced ask names its seller; the match continues the offer") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("sale"), () => saleRun(h, price, mockOracle(ctx, h)), ctx)
      report("sale", seen)
      seen.size shouldBe 9
      seen.flatMap(_.named).toSet should contain allOf ("Order R6", "Bond R5", "LendOffer R4", "PricedAsk R4")
      seen.forall(_.absent) shouldBe true
    }
  }

  property("guard: the cancelled order and the filled one name the borrower; the refund names no script") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("guard"), () => guardRun(h, price, mockOracle(ctx, h)), ctx)
      report("guard", seen)
      seen.size shouldBe 6
      seen.flatMap(_.named).toSet should contain allOf ("Order R6", "Bond R5")
      seen.find(_.label.contains("cancels")).get.named shouldBe empty
      seen.forall(_.absent) shouldBe true
    }
  }

  property("priced: the priced order names the borrower; the fill continues the offer") {
    withCtx { ctx =>
      val h = setup(ctx)
      val seen = audit(Set("priced"), () => pricedRun(h, price, mockOracle(ctx, h)), ctx)
      report("priced", seen)
      seen.size shouldBe 8
      seen.flatMap(_.named).toSet should contain allOf ("PricedOrder R6", "Bond R5", "LendOffer R4")
      seen.forall(_.absent) shouldBe true
    }
  }

  property("a named script that is only an input's script is written to variable 64: an input's script does not count") {
    withCtx { ctx =>
      val h = setup(ctx)
      beginRun("input only", "an offer names a script that only an input has")
      val w = worldOf(h, h + 200L, 0L, cover150(price, offeredRepayment), offeredRepayment)
      val bounds = Bounds(couponOf(principalUnits), Coupons, 1000L, Grace.toLong, 1000L)
      // A box anyone can spend is INPUTS(0). Its script is named by the lend offer (R4) that Charlie posts,
      // and no output of the transaction has that script: the offer, the fee and Charlie's change do not.
      val free = inputAt(UTXO(Contract.SIGMA_TRUE, 2L * minBox, Seq.empty, Seq.empty, Some(h)), ctx, 91)
      val offer = offerBox(w, bounds, alwaysTrue(ctx), primary = true, h + 400L)
        .withRegNum(4, bytesValue(hashOf(Contract.SIGMA_TRUE)))
      ok(Step("-", "Charlie posts an offer that names the script of an input", charlie, h + 1, Seq(free), Seq(offer)))
      failures shouldBe empty
      val built = signedTxs.last
      val seen = check(built, ctx)
      info(s"${built.label}: ${seen.named.mkString(",")}; scripts in variable 64: ${seen.disclosed}")
      seen.named shouldBe Seq("LendOffer R4")
      // The named script is the free box's own, so no output has it: it has to travel in variable 64.
      seen.absent shouldBe false
      seen.disclosed shouldBe 1
      built.tx.getOutputsToSpend.asScala.map(_.getErgoTree.bytes.toSeq) should not contain Contract.SIGMA_TRUE.ergoTree.bytes.toSeq
      built.inputs.head.input.getErgoTree.bytes.toSeq shouldBe Contract.SIGMA_TRUE.ergoTree.bytes.toSeq
    }
  }

  property("a ZC sale order and a ZC priced ask posted by another than their seller carry the seller's script in variable 64") {
    withCtx { ctx =>
      val h = setup(ctx)
      beginRun("listed for David", "Charlie posts asks that name David")
      val w = worldOf(h, h + 200L, 0L, cover150(price, offeredRepayment), offeredRepayment)
      val asset = org.ergoplatform.sdk.ErgoId.create("5b" * 32)
      val free = inputAt(UTXO(Contract.SIGMA_TRUE, 2L * minBox, Seq(org.lithosprotocol.sigmafi.mutations.Token(asset, 1L)), Seq.empty, Some(h)), ctx, 92)
      val listing = askBox(Live(w, Array.emptyByteArray, free, None, free, h))
      for ((name, box) <- Seq("SaleOrder" -> saleBox(w, asset, principalUnits), "PricedAsk" -> listing.setTokens(free.tokens: _*))) withClue(s"$name: ") {
        ok(Step("-", s"Charlie posts a $name for David", charlie, h + 1, Seq(free), Seq(box.setCreationHeight(h + 1))))
        failures shouldBe empty
        val seen = check(signedTxs.last, ctx)
        seen.named shouldBe Seq(s"$name R4")
        seen.disclosed shouldBe 1
      }
    }
  }

  property("two variables on INPUTS(0): the JSON order the signing fix reads covers variable 64") {
    withCtx { ctx =>
      val h = setup(ctx)
      runs(h, price, mockOracle(ctx, h)).foreach(_._2())
      failures shouldBe empty
      val multi = signedTxs.flatMap { b =>
        val order = jsonVarOrder(b.tx.toJson(false))
        b.inputs.zipWithIndex.collect { case (in, 0) if in.ctxVars.exists(_.getId == DisclosureVar) && in.ctxVars.size > 1 => (b, in, order) }
      }
      signedTxs.foreach { b =>
        val v = b.inputs.head.ctxVars.map(_.getId.toInt)
        if (v.contains(DisclosureVar.toInt)) println(s"FIVAR64|${b.run}|${b.label}|vars on INPUTS(0): ${v.mkString(",")}")
      }
      info(s"transactions with variable 64 beside another variable on INPUTS(0): ${multi.size}")
      multi should not be empty
      multi.foreach { case (b, in, order) =>
        withClue(s"${b.run}: ${b.label}: ") {
          // The fix finds this input, with every one of its variables, in the transaction's JSON.
          val id = in.id.toString
          order.keySet should contain(id)
          order(id).toSet shouldBe in.ctxVars.map(_.getId).toSet
          order(id) should contain(DisclosureVar)
          // And applying that order leaves exactly those variables, in that order, on the box.
          val saved = varOrder
          varOrder = order
          val again = try orderedVars(in) finally varOrder = saved
          val ext = again.input.asInstanceOf[org.ergoplatform.appkit.impl.InputBoxImpl].getExtension.values.keys.toSeq
          ext shouldBe order(id)
          info(s"${b.label}: held order ${in.ctxVars.map(_.getId).mkString(",")}; JSON order ${order(id).mkString(",")}")
        }
      }
    }
  }

  property("no FI contract, nor the ZC sale order, reads a context variable in 64..127") {
    val files = new java.io.File("contracts/bonds").listFiles().toSeq.flatMap(d => Option(d.listFiles()).toSeq.flatten) ++
      new java.io.File("contracts/bonds/fi").listFiles().toSeq.flatMap(d => Option(d.listFiles()).toSeq.flatten)
    val ergo = files.filter(_.getName.endsWith(".ergo")).distinct
    ergo.map(_.getName) should contain allOf ("FI_Standard_Bond.ergo", "FI_Standard_LendOffer.ergo", "FI_Standard_Order.ergo",
      "FI_Standard_PricedOrder.ergo", "FI_Standard_AccruedAsk_Pricing.ergo", "FI_Standard_YieldOrder_Pricing.ergo",
      "FI_Standard_FractionalMint.ergo", "FI_Standard_FractionalVault.ergo", "ZC_Standard_SaleOrder.ergo",
      "ZC_Standard_PricedAsk.ergo")
    val call = """(getVar|executeFromVar)\s*(\[[^(]*\])?\s*\(([^)]*)\)""".r
    var calls = 0
    ergo.foreach { f =>
      val src = scala.io.Source.fromFile(f)
      val code = try src.getLines().map(_.takeWhile(_ != '/')).mkString("\n") finally src.close()
      call.findAllMatchIn(code).foreach { m =>
        calls += 1
        withClue(s"${f.getName}: ${m.matched}: ") {
          m.group(3).trim should fullyMatch regex """\d+"""
          m.group(3).trim.toInt should be < 64
        }
      }
    }
    calls should be > 40
    info(s"$calls getVar/executeFromVar calls in ${ergo.size} contracts, all with literal indices below 64")
  }
}
