package org.lithosprotocol.sigmafi
package specs.series

import com.google.gson.JsonParser
import org.bouncycastle.util.encoders.Hex
import org.ergoplatform.appkit._
import org.ergoplatform.appkit.impl.{BlockchainContextImpl, ScalaBridge}
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.BondSpecBase
import org.lithosprotocol.sigmafi.specs.harness.ContractSpecBase
import org.lithosprotocol.sigmafi.standard.{Market, SeriesContracts}
import scorex.crypto.authds.avltree.batch.{BatchAVLProver, Insert, Lookup}
import scorex.crypto.authds.{ADKey, ADValue}
import scorex.crypto.hash.{Blake2b256, Digest32}

import scala.collection.JavaConverters._
import scala.io.Source

/** The production order with stand-in Lithos identities, whose scripts a spec can satisfy. */
private object TestLithos {
  val configNft: Array[Byte] = Array.fill[Byte](32)(0x51)
  val collateralToken: Array[Byte] = Array.fill[Byte](32)(0x52)
  private var cache: Option[(Map[Market, Contract], Contract, Contract)] = None

  private def script(ctx: BlockchainContext, body: String): Contract =
    Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.empty(), body))

  /** Orders by market, the gate and the Holding script. */
  def compile(ctx: BlockchainContext): (Map[Market, Contract], Contract, Contract) = synchronized {
    cache.getOrElse {
      val gate = script(ctx, "{ sigmaProp(HEIGHT > 5) }")
      val ids = SeriesContracts.LithosIds(collateralToken, configNft, gate.hashedPropBytes)
      val set = SeriesContracts.compile(ctx)
      val result = (Market.withOracle.map(m => m -> SeriesContracts.compileLithosOrder(ctx, m, set.market(m).guard, ids)).toMap,
        gate, script(ctx, "{ sigmaProp(HEIGHT > 6) }"))
      cache = Some(result)
      result
    }
  }
}

/**
 * The protected order. Proofs come from a real AVL+ prover over a small tree, whose digest replaces the state
 * root of the mocked parent header. No node has validated these transactions.
 */
class SeriesLithosOrderSpec extends SeriesSuite {
  import BondSpecBase._

  private val fillFee = 5000000L
  private val refundFee = 2000000L

  private def withParent[A](digest: Array[Byte])(f: BlockchainContext => A): A = {
    def read(name: String): String = {
      val src = Source.fromResource(s"mockwebserver/node_responses/$name")
      try src.mkString finally src.close()
    }
    val info = read("response_NodeInfo_v6.json")
    // Appkit signs as if re-mining the tip, so the tip's parent supplies the root. Changing that
    // header changes its id, which the tip must then name.
    val tip = new JsonParser().parse(info).getAsJsonObject.get("fullHeight").getAsInt
    val headers = new JsonParser().parse(read("response_LastHeaders_v6.json")).getAsJsonArray
    def set(height: Int, key: String, bytes: Array[Byte]): Unit =
      headers.iterator().asScala.map(_.getAsJsonObject).find(_.get("height").getAsInt == height).get
        .addProperty(key, Hex.toHexString(bytes))
    def open[B](g: BlockchainContext => B): B =
      new FileMockedErgoClient(Seq(info, headers.toString).asJava, Seq.empty[String].asJava, true).execute(ctx => g(ctx))
    set(tip - 1, "stateRoot", digest)
    val parentId = open(ctx => ScalaBridge.toSigmaHeader(ctx.asInstanceOf[BlockchainContextImpl].getHeaders.get(1)).id.toArray)
    set(tip, "parentId", parentId)
    open(f)
  }

  /** A UTXO set holding these boxes among 200 others. */
  private class Utxos(boxes: Seq[InputUTXO]) {
    private def prover() = {
      val p = new BatchAVLProver[Digest32, Blake2b256.type](keyLength = 32, valueLengthOpt = None)
      val filler = (1 to 200).map(i => Blake2b256.hash(s"filler $i") -> Array.fill[Byte](120)(i.toByte))
      (filler ++ boxes.map(b => (b.id.getBytes: Array[Byte]) -> b.bytes)).foreach { case (k, v) =>
        p.performOneOperation(Insert(ADKey @@ k, ADValue @@ v)).get
      }
      p.generateProof()
      p
    }
    val digest: Array[Byte] = prover().digest
    def prove(ids: Seq[ErgoId]): Array[Byte] = {
      val p = prover()
      ids.foreach(id => p.performOneOperation(Lookup(ADKey @@ id.getBytes)).get)
      p.generateProof()
    }
  }

  private case class Loan(slot: InputUTXO, bond: InputUTXO) {
    val asset: ErgoId = slot.tokens.head.id
  }

  /** A pool with n loans copied from one genuinely signed purchase, under distinct bond assets. */
  private case class Scene(ctx: BlockchainContext, kind: Kind, n: Int, later: Int = 1000) {
    val w = World(ctx, kind)
    val (scripts, gate, holding) = TestLithos.compile(ctx)
    val script: Contract = scripts(w.market)
    ContractSpecBase.nameScript(script, s"lithos order $kind")
    val h: Int = w.h + later
    val owner = lender(ctx)
    val price: Long = w.seed / 4
    val Position(flow, slot0, bond0, lent, _) =
      w.lend(w.poolIn(), price, extra = price / 10)
    val face: Long = flow.data.head
    private def assetId(i: Int): ErgoId = new ErgoId(
      (if (i % 2 == 0) 0x10 else 0xe0).toByte +: Array.fill[Byte](27)(7) :+ 0.toByte :+ (i >> 16).toByte :+ (i >> 8).toByte :+ i.toByte)
    /** Sorted by asset as the contract reads them: signed 256-bit numbers. */
    val positions: Seq[Loan] = (0 until n).map { i =>
      val id = assetId(i)
      Loan(
        inputAt(slot0.toUTXO.setTokens(Token(id, 1L), slot0.tokens(1)).setCreationHeight(w.h), ctx, i, "a1" * 32),
        inputAt(bond0.toUTXO.setTokens((Token(id, 2L) +: bond0.tokens.tail): _*).setCreationHeight(w.h), ctx, i, "a2" * 32))
    }.sortBy(p => BigInt(p.asset.getBytes))
    val unitState: Seq[Long] = w.state(lent)
    val pool: InputUTXO = inputAt(w.pool(w.seed, w.seed * w.units * (n / 4 + 1), unitState.map(_ * n))
      .setTokens(Seq(Token(lpId, issued - w.seed * w.units * (n / 4 + 1)), Token(markerId, Long.MaxValue - n)) ++
        w.currency(w.seed): _*).setCreationHeight(w.h), ctx, 3, "a3" * 32)

    def order(amount: Long = w.seed / 10, floor: Long = 1L, expiry: Long = h + 100L,
              progress: Seq[Long] = Seq(0, 0, 0), last: Array[Byte] = Array.emptyByteArray, index: Int = 1,
              txId: String = "a4" * 32, by: ErgoProver = owner): InputUTXO =
      inputAt(UTXO(script, fillFee + minBox + (if (w.erg) amount else 400000000L), w.currency(amount), Seq(
        bytesValue(hashOf(contractOf(by))), bytesValue(lpId.getBytes ++ markerId.getBytes),
        longsValue(floor, fillFee, refundFee, expiry), bytesValue(last), longsValue(progress: _*)))
        .setCreationHeight(w.h), ctx, index, txId)

    def advanced(o: InputUTXO, last: Array[Byte], progress: Seq[Long], at: Int = h): UTXO =
      o.toUTXO.withRegNum(7, bytesValue(last)).withRegNum(8, longsValue(progress: _*)).setCreationHeight(at)

    private def lead(o: InputUTXO, op: Int, first: Int): InputUTXO =
      o.withCtxVar(0, ErgoValue.of(op.toByte)).withCtxVar(1, ErgoValue.of(first))

    def check(orders: Seq[InputUTXO], ps: Seq[Loan], counted: Long = 0L, height: Int = h,
              edit: UTXO => UTXO = identity, bonds: Seq[InputUTXO] = null): UnsignedTransaction = {
      val inputs = lead(orders.head, 0, 0).withCtxVar(2, ErgoValue.of(ps.size)) +: orders.tail.map(lead(_, 0, 0))
      val outs = orders.map(o => edit(advanced(o, ps.last.asset.getBytes, Seq(height, counted + ps.size, 0), height)))
      buildAt(ctx, height, inputs :+ funding(ctx, w.runner, 40), outs, w.runner.getAddress,
        dataInputs = ps.map(_.slot) ++ Option(bonds).getOrElse(ps.map(_.bond)))
    }

    def value(o: InputUTXO): Long = if (w.erg) o.value - fillFee - minBox else o.tokens.head.amount
    def share(in: InputUTXO, o: InputUTXO, at: Int = h): Long = w.sharesFor(in, value(o), at)

    def fill(orders: Seq[InputUTXO], in: InputUTXO = pool, proof: Array[Byte] = null, ps: Seq[Loan] = Nil,
             height: Int = h, extra: Long = 0L, bump: Long = 0L, tag: Boolean = true, short: Long = 0L,
             lithos: Option[(Seq[InputUTXO], Seq[(Byte, Int)])] = None,
             runner: ErgoProver = w.runner, wallet: InputUTXO => InputUTXO = identity): UnsignedTransaction = {
      // By default the runner is this block's Lithos producer. `lithos` gives other data inputs, and vars 4 to 6.
      val (data, vars) = lithos.getOrElse(block(runner, height) -> (0 to 2).map(i => (4 + i).toByte -> (2 * ps.size + i)))
      val units = orders.map(o => share(in, o, height) + bump)
      val amount = orders.map(value).sum + extra
      val sum = units.sum + (if (extra > 0) w.sharesFor(in, extra, height) else 0L)
      val next = in.toUTXO.addValue(if (w.erg) amount else w.contribution(in, sum))
        .setTokens((Seq(in.tokens.head - sum, in.tokens(1)) ++ w.currency(w.cash(in) + amount)): _*).setCreationHeight(height)
      val outs = orders.zip(units).map { case (o, u) =>
        val change = if (w.erg) minBox else o.value - fillFee - w.contribution(in, u)
        UTXO(contractOf(owner), change - short, Seq(Token(in.tokens.head.id, u)),
          Seq(bytesValue(if (tag) o.id.getBytes else Array.fill[Byte](32)(4))))
      }
      val base = lead(orders.head, 1, 1).withCtxVar(2, ErgoValue.of(ps.size))
      val proven = if (proof == null) base else base.withCtxVar(3, bytesValue(proof))
      val first = vars.foldLeft(proven) { case (o, (k, v)) => o.withCtxVar(k, ErgoValue.of(v)) }
      val more = if (extra > 0) Seq(UTXO(contractOf(runner), minBox, Seq(Token(in.tokens.head.id, sum - units.sum)))) else Nil
      buildAt(ctx, height, Seq(at(op(in, w.c.depositRedeem), 4, 0).withCtxVar(5, ErgoValue.of(height)), first) ++ orders.tail.map(lead(_, 1, 1)) :+
        wallet(funding(ctx, runner, 41, slack, w.currency(extra))), (next +: outs) ++ more, runner.getAddress,
        dataInputs = ps.map(_.slot) ++ ps.map(_.bond) ++ data)
    }

    /** Joins the direct sweep of one repaid position. */
    def join(o: InputUTXO, in: InputUTXO, p: Loan, vault: InputUTXO, proof: Array[Byte], counted: Long,
             last: Array[Byte]): UnsignedTransaction = {
      val s = w.state(in)
      val next = in.toUTXO.addValue(p.slot.value + vault.value - 2 * minFee)
        .setTokens((Seq(in.tokens.head, in.tokens(1) + 1L) ++
          w.currency(w.cash(in) + (if (w.erg) 0L else face))): _*)
        .withRegNum(4, longsValue(s.zip(unitState).map { case (a, b) => a - b }: _*)).setCreationHeight(h)
      buildAt(ctx, h, Seq(at(op(in, w.c.sweepSlots), 4, 0), lead(o, 3, 1).withCtxVar(3, bytesValue(proof)),
        at(p.slot, 1, 0), vault, funding(ctx, w.runner, 42)),
        Seq(next, advanced(o, last, Seq(h, counted, 1))), w.runner.getAddress, burn = Seq(Token(p.asset, 3L)))
    }
    /** Joins an ordinary deposit instead of a sweep. */
    def joinDeposit(o: InputUTXO, proof: Array[Byte], counted: Long, last: Array[Byte]): UnsignedTransaction = {
      val amount = w.seed / 10
      val units = w.sharesFor(pool, amount, h)
      val next = pool.toUTXO.addValue(if (w.erg) amount else w.contribution(pool, units))
        .setTokens((Seq(pool.tokens.head - units, pool.tokens(1)) ++ w.currency(w.cash(pool) + amount)): _*).setCreationHeight(h)
      buildAt(ctx, h, Seq(at(op(pool, w.c.depositRedeem), 4, 0).withCtxVar(5, ErgoValue.of(h)), lead(o, 3, 1).withCtxVar(3, bytesValue(proof)),
        funding(ctx, w.runner, 43, slack, w.currency(amount))), Seq(next, advanced(o, last, Seq(h, counted, 1)),
        UTXO(contractOf(w.runner), minBox, Seq(Token(pool.tokens.head.id, units)))), w.runner.getAddress)
    }
    /** The two-unit repayment vault a position's bond settles into. */
    def vault(p: Loan): InputUTXO = {
      val paid = w.repay(Position(flow, slot0, bond0, lent, price), h - 1)
      inputAt(paid.toUTXO.setTokens((Token(p.asset, paid.tokens.head.amount) +: paid.tokens.tail): _*)
        .setCreationHeight(h - 1), ctx, 7, "a5" * 32)
    }

    /** The current block's beacon, emission config and Holding. */
    def block(producer: ErgoProver, height: Int = h, holdingTx: String = "b1" * 32): Seq[InputUTXO] = {
      val zero = ErgoValue.of(0L)
      Seq(
        inputAt(UTXO(gate, minBox, Seq(Token(new ErgoId(TestLithos.collateralToken), 1L)))
          .setCreationHeight(height), ctx, 5, "b1" * 32),
        inputAt(UTXO(gate, minBox, Seq(Token(new ErgoId(TestLithos.configNft), 1L)),
          Seq(zero, zero, zero, bytesValue(holding.hashedPropBytes))), ctx, 0, "b2" * 32),
        inputAt(UTXO(holding, minBox, Nil, Seq(zero, zero, zero, longsValue(height, height, 0L),
          bytesValue(hashOf(contractOf(producer))))), ctx, 0, holdingTx))
    }
  }

  /** Builds the scene twice: once to learn its box IDs, then under the parent root they produce. */
  private def run(kind: Kind, n: Int, in: Scene => Seq[InputUTXO] = s => Seq(s.pool))(f: (Scene, Utxos) => Unit): Unit = {
    val utxos = withCtx(ctx => new Utxos(in(Scene(ctx, kind, n))))
    withParent(utxos.digest)(ctx => f(Scene(ctx, kind, n), utxos))
  }

  for (kind <- kinds) {
    property(s"$kind one fill checks every loan and pays the pool's exact accrual price") {
      run(kind, 3) { (s, u) =>
        val o = s.order()
        val proof = u.prove(Seq(s.pool.id))
        accepts(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions, bump = -1L))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions, bump = 1L))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions, tag = false))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions, short = 1L))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), proof = proof, ps = s.positions, extra = s.w.seed / 10))
        val units = s.share(s.pool, o)
        accepts(s.w.runner, s.fill(Seq(s.order(floor = units)), proof = proof, ps = s.positions))
        rejectsAtSigning(s.w.runner, s.fill(Seq(s.order(floor = units + 1)), proof = proof, ps = s.positions))
        rejectsAtSigning(s.w.runner, s.fill(Seq(s.order(expiry = s.h)), proof = proof, ps = s.positions))
      }
    }

    property(s"$kind three chained transactions check nine loans for two depositors, then fill both") {
      run(kind, 9) { (s, u) =>
        val orders = Seq(s.order(index = 1), s.order(amount = s.w.seed / 5, index = 2))
        val chained = s.positions.grouped(3).foldLeft((orders, 0L)) { case ((os, counted), ps) =>
          val signed = accepts(s.w.runner, s.check(os, ps, counted))
          (Seq(output(signed, 0), output(signed, 1)), counted + ps.size)
        }._1
        val signed = accepts(s.w.runner, s.fill(chained, proof = u.prove(Seq(s.pool.id))))
        output(signed, 1).tokens.head.amount shouldBe s.share(s.pool, orders.head)
        output(signed, 2).tokens.head.amount shouldBe s.share(s.pool, orders(1))
      }
    }

    property(s"$kind an incomplete, repeated, stale or borrowed count never fills") {
      run(kind, 4) { (s, u) =>
        val proof = u.prove(Seq(s.pool.id))
        val o = s.order()
        val ps = s.positions
        def reject(tx: => UnsignedTransaction): Unit = rejectsAtSigning(s.w.runner, tx)
        reject(s.fill(Seq(o), proof = proof, ps = ps.take(3)))
        reject(s.fill(Seq(o), proof = proof, ps = ps.take(3) :+ ps(2)))
        reject(s.fill(Seq(o), proof = proof, ps = ps.reverse))
        val half = output(accepts(s.w.runner, s.check(Seq(o), ps.take(2))), 0)
        accepts(s.w.runner, s.fill(Seq(half), proof = proof, ps = ps.drop(2)))
        reject(s.fill(Seq(half), proof = proof, ps = ps.take(2)))
        reject(s.fill(Seq(half), proof = proof, ps = ps.slice(1, 3)))
        reject(s.check(Seq(half), ps.slice(1, 3), counted = 2L))
        // One block later the count restarts from zero, so the order recovers by itself.
        val later = s.h + 1
        reject(s.fill(Seq(half), proof = proof, ps = ps.drop(2), height = later))
        reject(s.check(Seq(half), ps.drop(2), counted = 2L, height = later))
        accepts(s.w.runner, s.check(Seq(half), ps, height = later))
        // A forged leader cannot lend its count to an honest order.
        val forged = s.order(progress = Seq(s.h, 4, 0), last = ps.last.asset.getBytes, index = 5)
        reject(s.fill(Seq(forged, o), proof = proof))
        val linked = s.order(progress = Seq(s.h, 4, 1), last = ps.last.asset.getBytes, index = 5)
        reject(s.fill(Seq(linked), proof = proof.take(0)))
      }
    }

    property(s"$kind an order never follows a lead, nor trusts a pool, old enough to be spent for storage rent") {
      withCtx { ctx =>
        // From that age the node may accept an input without running its script, whatever its context variables claim.
        // A follower leaves the shared checks to the lead, so only its own script is run here.
        val age = 1051200
        val s = Scene(ctx, kind, 3, later = age + 1000)
        def aged(b: InputUTXO, blocks: Int, i: Int): InputUTXO = inputAt(b.toUTXO.setCreationHeight(s.h - blocks), ctx, i, "a6" * 32)
        val mine = aged(s.order(index = 2), 10, 2)
        def fill(lead: Int, pool: Int) = s.fill(Seq(aged(s.order(amount = s.w.seed / 20), lead, 1), mine), in = aged(s.pool, pool, 3))
        Seq((10, 10, true), (age - 1, age - 1, true), (age, 10, false), (10, age, false)).foreach { case (lead, pool, good) =>
          withClue(s"fill, lead $lead, pool $pool: ") {
            scriptAllows(fill(lead, pool), 2) shouldBe good
            // No loan was checked and no proof given, so a lead whose script does run refuses.
            scriptAllows(fill(lead, pool), 1) shouldBe false
          }
        }
        def check(lead: Int) = s.check(Seq(aged(s.order(amount = s.w.seed / 20), lead, 1), mine), s.positions)
        scriptAllows(check(age - 1), 1) shouldBe true
        scriptAllows(check(age), 1) shouldBe false
      }
    }

    property(s"$kind a settled loan, a foreign bond or an altered order fails the check") {
      run(kind, 3) { (s, _) =>
        val o = s.order()
        val ps = s.positions
        def reject(tx: => UnsignedTransaction): Unit = rejectsAtSigning(s.w.runner, tx)
        accepts(s.w.runner, s.check(Seq(o), ps))
        reject(s.check(Seq(o), ps, bonds = ps.take(2).map(_.bond) :+ s.vault(ps(2))))
        reject(s.check(Seq(o), ps, bonds = Seq(ps(1), ps(0), ps(2)).map(_.bond)))
        val auctioned = ps(2).copy(slot = inputAt(ps(2).slot.toUTXO.withRegNum(9, ErgoValue.of(1.toByte)), s.ctx, 8))
        reject(s.check(Seq(o), ps.take(2) :+ auctioned))
        val foreign = ps(2).copy(slot = inputAt(ps(2).slot.toUTXO.setTokens(ps(2).slot.tokens.head, Token(lpId, 1L)), s.ctx, 8))
        reject(s.check(Seq(o), ps.take(2) :+ foreign))
        reject(s.check(Seq(o), ps, edit = _.withRegNum(8, longsValue(s.h, 4L, 0L))))
        reject(s.check(Seq(o), ps, edit = _.withRegNum(8, longsValue(s.h, 3L, 1L))))
        reject(s.check(Seq(o), ps, edit = _.withRegNum(8, longsValue(s.h + 1L, 3L, 0L))))
        reject(s.check(Seq(o), ps, edit = _.withRegNum(6, longsValue(1L, fillFee + 1, refundFee, s.h + 100L))))
        reject(s.check(Seq(o), ps, edit = _.withRegNum(4, bytesValue(hashOf(contractOf(s.w.runner))))))
        reject(s.check(Seq(o), ps, edit = u => u.addValue(-1L)))
      }
    }

    property(s"$kind an order trusts no lead and no pool but the genuine ones, and is paid to its own owner") {
      // Each order's script is run alone: a look-alike lead or pool would refuse nothing by itself.
      run(kind, 0) { (s, _) =>
        def filled(in: UTXO, o: InputUTXO = s.order()): Boolean = scriptAllows(s.fill(Seq(o), in = inputAt(in, s.ctx, 3, "a3" * 32)), 1)
        val pool = s.pool.toUTXO
        filled(pool) shouldBe true
        filled(pool.setContract(otherTree(s.ctx))) shouldBe false
        filled(pool.setTokens((Token(lpId, issued / 2 - 1L) +: pool.tokens.tail): _*)) shouldBe false
        filled(pool.setTokens(pool.tokens.updated(1, Token(otherBondAsset, Long.MaxValue)): _*)) shouldBe false
        // The output goes to the scene's owner, and this order belongs to somebody else.
        filled(pool, s.order(by = s.w.runner)) shouldBe false
      }
      run(kind, 3) { (s, _) =>
        val mine = s.order(index = 2)
        def followed(lead: InputUTXO): Boolean = scriptAllows(s.check(Seq(lead, mine), s.positions), 1)
        val good = s.order()
        followed(good) shouldBe true
        followed(inputAt(good.toUTXO.setContract(otherTree(s.ctx)), s.ctx, 1)) shouldBe false
        followed(inputAt(good.toUTXO.withRegNum(5, bytesValue(lpId.getBytes ++ otherBondAsset.getBytes)), s.ctx, 1)) shouldBe false
        followed(s.order(progress = Seq(s.h, 1, 0), last = Array.fill[Byte](32)(1))) shouldBe false
        def left(edit: UTXO => UTXO): Boolean = scriptAllows(s.check(Seq(good), s.positions, edit = edit), 0)
        left(identity) shouldBe true
        left(_.setContract(otherTree(s.ctx))) shouldBe false
        left(_.withRegNum(7, bytesValue(Array.fill[Byte](32)(127)))) shouldBe false
        left(u => u.setRegs(u.registers :+ emptyBytes: _*)) shouldBe false
      }
    }

    property(s"$kind a pool box missing from the parent block cannot fill") {
      run(kind, 3) { (s, u) =>
        val o = s.order()
        val moved = inputAt(s.pool.toUTXO, s.ctx, 3, "c3" * 32)
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), in = moved, proof = u.prove(Seq(s.pool.id)), ps = s.positions))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), in = moved, proof = u.prove(Seq(moved.id)), ps = s.positions))
      }
      // An order that joined an ordinary deposit follows the pool, and still needs every loan.
      run(kind, 3) { (s, u) =>
        def follow(ps: Seq[Loan]): UnsignedTransaction = {
          val counted = output(accepts(s.w.runner, s.check(Seq(s.order()), ps)), 0)
          val joined = accepts(s.w.runner, s.joinDeposit(counted, u.prove(Seq(s.pool.id)), ps.size, ps.last.asset.getBytes))
          s.fill(Seq(output(joined, 1)), in = output(joined, 0))
        }
        accepts(s.w.runner, follow(s.positions))
        rejectsAtSigning(s.w.runner, follow(s.positions.take(2)))
      }
      // An empty portfolio needs no history.
      run(kind, 0) { (s, _) => accepts(s.w.runner, s.fill(Seq(s.order()))) }
    }

    property(s"$kind check, sweep and fill chain in one block, but only over loans settled in the parent") {
      def boxes(s: Scene) = Seq(s.pool, s.vault(s.positions(1)))
      run(kind, 3, boxes) { (s, u) =>
        val Seq(a, dead, b) = s.positions
        val vault = s.vault(dead)
        val counted = output(accepts(s.w.runner, s.check(Seq(s.order()), Seq(a, b))), 0)
        val proof = u.prove(Seq(vault.id, s.pool.id))
        val swept = accepts(s.w.runner, s.join(counted, s.pool, dead, vault, proof, 2, b.asset.getBytes))
        val (pool, o) = (output(swept, 0), output(swept, 1))
        accepts(s.w.runner, s.fill(Seq(o), in = pool))
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), in = s.pool, proof = u.prove(Seq(s.pool.id))))
        // A pool from any other transaction is not linked.
        rejectsAtSigning(s.w.runner, s.fill(Seq(o), in = inputAt(pool.toUTXO, s.ctx, 0, "c4" * 32)))
        rejectsAtSigning(s.w.runner, s.check(Seq(o), Seq(b), counted = 2L))
        // Loan a repaid in this very block: sweeping it would let its stale bond stand in for `dead`.
        val fresh = s.vault(a)
        rejectsAtSigning(s.w.runner, s.join(counted, s.pool, a, fresh, u.prove(Seq(fresh.id, s.pool.id)), 2, b.asset.getBytes))
        rejectsAtSigning(s.w.runner, s.join(counted, s.pool, a, fresh, u.prove(Seq(s.pool.id)), 2, b.asset.getBytes))
      }
    }

    property(s"$kind a fill needs this block's own Holding and its producer") {
      run(kind, 2) { (s, u) =>
        val proof = u.prove(Seq(s.pool.id))
        val producer = other(s.ctx)
        val vars = Seq(4.toByte -> 4, 5.toByte -> 5, 6.toByte -> 6)
        def tx(data: Seq[InputUTXO], runner: ErgoProver = producer) = s.fill(Seq(s.order()), proof = proof,
          ps = s.positions, lithos = Some(data -> vars), runner = runner)
        accepts(producer, tx(s.block(producer)))
        rejectsAtSigning(s.w.runner, tx(s.block(producer), s.w.runner))
        rejectsAtSigning(producer, tx(s.block(producer, height = s.h - 1)))
        rejectsAtSigning(producer, tx(s.block(producer, holdingTx = "b3" * 32)))
        rejectsAtSigning(producer, s.fill(Seq(s.order()), proof = proof, ps = s.positions, lithos = Some(Nil -> Nil), runner = producer))
      }
    }

    property(s"$kind the owner can always cancel, and anyone can return an expired order") {
      withCtx { ctx =>
        val s = Scene(ctx, kind, 1)
        val o = s.order()
        def cancel(by: ErgoProver) = buildAt(ctx, s.h, Seq(o, funding(ctx, by, 9)),
          Seq(UTXO(contractOf(by), o.value, o.tokens)), by.getAddress)
        accepts(s.owner, cancel(s.owner))
        rejectsAtSigning(s.w.runner, cancel(s.w.runner))
        def refund(h: Int, cut: Long = refundFee, tag: Array[Byte] = o.id.getBytes) = buildAt(ctx, h,
          Seq(o.withCtxVar(0, ErgoValue.of(2.toByte)), funding(ctx, s.w.runner, 9)),
          Seq(UTXO(contractOf(s.owner), o.value - cut, o.tokens, Seq(bytesValue(tag)))), s.w.runner.getAddress)
        accepts(s.w.runner, refund(s.h + 100))
        rejectsAtSigning(s.w.runner, refund(s.h + 99))
        rejectsAtSigning(s.w.runner, refund(s.h + 100, refundFee + 1))
        rejectsAtSigning(s.w.runner, refund(s.h + 100, tag = Array.fill[Byte](32)(3)))
      }
    }
  }

  // ═══ EACH CHECK ALONE ═════════════════════════════════════════════════════

  private def yes(what: String, tx: UnsignedTransaction, input: Int = 1): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe true)
  private def no(what: String, tx: UnsignedTransaction, input: Int = 1): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe false)

  for (kind <- kinds) {
    property(s"$kind checking loans: what an order demands of the step, of its lead and of its own successor") {
      withCtx { ctx =>
        val s = Scene(ctx, kind, 3)
        val last = s.positions.last.asset.getBytes
        val done = Seq(s.h.toLong, 3L, 0L)
        val (good, mine) = (s.order(), s.order(index = 2))
        def step(lead: InputUTXO = good, op: Int = 0, first: Int = 0, follower: UTXO => UTXO = identity): UnsignedTransaction =
          buildAt(ctx, s.h, Seq(
            lead.withCtxVar(0, ErgoValue.of(op.toByte)).withCtxVar(1, ErgoValue.of(first)).withCtxVar(2, ErgoValue.of(3)),
            mine.withCtxVar(0, ErgoValue.of(op.toByte)).withCtxVar(1, ErgoValue.of(0)), funding(ctx, s.w.runner, 40)),
            Seq(s.advanced(lead, last, done), follower(s.advanced(mine, last, done))), s.w.runner.getAddress,
            dataInputs = s.positions.map(_.slot) ++ s.positions.map(_.bond))
        yes("the lead", step(), 0)
        yes("the follower", step())
        no("an unknown operation", step(op = 4), 0)
        no("a follower of an unknown operation", step(op = 4))
        // Once it follows a pool, an order counts no more loans: the pool has moved on.
        no("an order already linked to a pool", step(lead = s.order(progress = Seq(s.h, 0, 1))), 0)
        no("a lead that follows another", step(first = 1))
        no("a lead with another count", step(lead = s.order(progress = Seq(s.h, 1, 0))))
        no("a last loan other than the lead's", step(follower = _.withRegNum(7, bytesValue(Array.fill[Byte](32)(1)))))
        no("a count other than the lead's", step(follower = _.withRegNum(8, longsValue(s.h, 2L, 0L))))
        if (!s.w.erg) {
          def refund(tokens: Seq[Token]) = buildAt(ctx, s.h + 100, Seq(good.withCtxVar(0, ErgoValue.of(2.toByte)), funding(ctx, s.w.runner, 9)),
            Seq(UTXO(contractOf(s.owner), good.value - refundFee, tokens, Seq(bytesValue(good.id.getBytes)))), s.w.runner.getAddress)
          yes("refunded", refund(good.tokens), 0)
          no("refunded short of currency", refund(Seq(good.tokens.head - 1L)), 0)
        }
      }
    }

    property(s"$kind orders linked to a pool fill together only when one transaction linked them") {
      withCtx { ctx =>
        val s = Scene(ctx, kind, 0)
        def fill(linked: Long, tx: String) = s.fill(Seq(s.order(progress = Seq(s.h, 0, linked)),
          s.order(progress = Seq(s.h, 0, linked), index = 2, txId = tx)))
        yes("linked together", fill(1L, "a4" * 32), 2)
        no("linked by another transaction", fill(1L, "a7" * 32), 2)
        yes("not linked, from two transactions", fill(0L, "a7" * 32), 2)
      }
    }

    property(s"$kind joining a sweep: the pool is genuine, and it and every settled loan stood in the parent block") {
      def cashSlot(s: Scene): InputUTXO =
        inputAt(s.w.settled(Cash, s.face, s.face, marker = otherBondAsset).setCreationHeight(s.w.h), s.ctx, 9, "a8" * 32)
      def fake(s: Scene): InputUTXO = inputAt(s.pool.toUTXO.setContract(otherTree(s.ctx)), s.ctx, 3, "a9" * 32)
      run(kind, 0, s => Seq(s.pool, cashSlot(s), fake(s))) { (s, u) =>
        val o = s.order()
        // The order alone is run, so nothing here has to be a real sweep.
        def join(proved: Seq[ErgoId], slots: Seq[InputUTXO] = Nil, pool: InputUTXO = s.pool, counted: Long = 0L) =
          buildAt(s.ctx, s.h, Seq(pool, o.withCtxVar(0, ErgoValue.of(3.toByte)).withCtxVar(1, ErgoValue.of(1))
            .withCtxVar(3, bytesValue(if (proved.isEmpty) Array[Byte](0) else u.prove(proved)))) ++ slots :+ funding(s.ctx, s.w.runner, 42),
            Seq(UTXO(contractOf(s.w.runner), minBox), s.advanced(o, Array.emptyByteArray, Seq(s.h, counted, 1))), s.w.runner.getAddress)
        yes("the pool proved", join(Seq(s.pool.id)))
        // Even a pool with no loans: only a fill may skip the proof.
        no("nothing proved", join(Nil))
        no("a pool under another script", join(Seq(fake(s).id), pool = fake(s)))
        no("a count it never made", join(Seq(s.pool.id), counted = 1L))
        val slot = cashSlot(s)
        yes("a cash slot proved with the pool", join(Seq(slot.id, s.pool.id), Seq(slot)))
        no("a cash slot left unproved", join(Seq(s.pool.id), Seq(slot)))
      }
    }

    property(s"$kind Lithos only: the beacon, the config and the producer's consent are each the order's own check") {
      withCtx { ctx =>
        val producer = other(ctx)
        val vars = Seq(4.toByte -> 0, 5.toByte -> 1, 6.toByte -> 2)
        val s = Scene(ctx, kind, 0)
        val Seq(beacon, config, holding) = s.block(producer)
        def tx(b: InputUTXO = beacon, c: InputUTXO = config) =
          s.fill(Seq(s.order()), lithos = Some(Seq(b, c, holding) -> vars), runner = producer)
        def other1(box: InputUTXO, edit: UTXO => UTXO, index: Int, txId: String) = inputAt(edit(box.toUTXO), ctx, index, txId)
        yes("this block", tx())
        no("a beacon under another script", tx(b = other1(beacon, _.setContract(otherTree(ctx)).setCreationHeight(s.h), 5, "b1" * 32)))
        no("a beacon of an earlier height", tx(b = other1(beacon, _.setCreationHeight(s.h - 1), 5, "b1" * 32)))
        no("a config without its NFT", tx(c = other1(config, _.setTokens(Token(otherBondAsset, 1L)), 0, "b2" * 32)))

        // A box at the producer's script proves consent only while the node must run that script.
        val age = 1051200
        val old = Scene(ctx, kind, 0, later = age + 1000)
        def recent(b: InputUTXO, blocks: Int, i: Int): InputUTXO = inputAt(b.toUTXO.setCreationHeight(old.h - blocks), ctx, i, "a6" * 32)
        def consent(blocks: Int) = old.fill(Seq(recent(old.order(), 10, 1)), in = recent(old.pool, 10, 3),
          lithos = Some(old.block(producer) -> vars), runner = producer, wallet = recent(_, blocks, 41))
        yes("a producer's box under the age", consent(age - 1))
        no("a producer's box at the age", consent(age))
      }
    }
  }

  property("cost and size grow linearly with the loans checked in one transaction") {
    for (kind <- kinds) run(kind, 200) { (s, u) =>
      val o = s.order()
      val rows = Seq(1, 25, 50, 100, 200).map { n =>
        val signed = accepts(s.w.runner, s.check(Seq(o), s.positions.take(n)))
        (n, signed.getCost, signed.toBytes.length)
      }
      info(s"$kind check step (loans, cost, bytes): ${rows.mkString(" ")}")
      val filled = accepts(s.w.runner, s.fill(Seq(output(accepts(s.w.runner, s.check(Seq(o), s.positions)), 0)),
        proof = u.prove(Seq(s.pool.id))))
      info(s"$kind fill after 200 checked loans: cost ${filled.getCost}, ${filled.toBytes.length} bytes")
      val perLoan = (rows.last._2 - rows(3)._2).toDouble / 100
      val earlier = (rows(3)._2 - rows(2)._2).toDouble / 50
      perLoan should be < earlier * 1.3
    }
  }
}
