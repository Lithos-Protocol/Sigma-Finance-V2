package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * Cancelling an order, a priced order, a lend offer and a share mint request: the owner's input beside one output, named by
 * context variable 0, that takes everything the box held back to the owner's script under the box's own id. Each refusal
 * signs under the same contract without the one clause that refuses it.
 */
class FiStandardCancelRefundSpec extends AnyPropSpec with FiStandardPricingSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private type Edits = Seq[(String, String)]

  /** A box its owner can cancel; `hash` is the name its contract gives the owner's hash. */
  private case class Kept(name: String, hash: String, owner: BlockchainContext => ErgoProver, box: W => UTXO, script: (W, Edits) => Contract) {
    def in(w: W, index: Int, edits: Edits = Nil, value: Long = 0L): InputUTXO = {
      val u = box(w)
      inputAt(u.addValue(value).setContract(script(w, edits)).setCreationHeight(w.ctx.getHeight), w.ctx, index)
    }
  }

  private def mintWith(w: W, edits: Edits): Contract = if (edits.isEmpty) mintOf(w) else
    FiStandardSpecBase.variant(w.ctx, s"share mint|${w.erg}|${edits.mkString}",
      FiStandardSpecBase.edited(ScriptGenerator.mkScript(FiStandardSharesSpecBase.MintPath), edits),
      "CONST_FRACTIONAL_VAULT_HASH" -> Colls.fromArray(fvOf(w).hashedPropBytes))

  private def pricedBox(w: W): UTXO = pricedFill(w, priceOf(w), Seq(0L, 0L, 1L, 0L)).order

  private val order = Kept("order", "borrowerHash", c => borrower(c), w => orderBox(w), (w, e) => orderWith(w, e: _*))
  private val pricedOrder = Kept("priced order", "borrowerHash", c => borrower(c), w => pricedBox(w), (w, e) => pricedOrderWith(w, e: _*))
  private val offer = Kept("lend offer", "ownerHash", c => lender(c), w => fiOffer(w), (w, e) => offerWith(w, e: _*))
  private val request = Kept("share mint request", "ownerHash", c => lender(c), w => requestBox(w), (w, e) => mintWith(w, e))
  private val all = Seq(order, pricedOrder, offer, request)

  private val anyId = "back.R4[Coll[Byte]].get == SELF.id &&" -> "true &&"
  private val anyTokens = "back.tokens == SELF.tokens" -> "true"

  /** A world whose order is still open 1010 blocks from now, so that nothing here is an expiry refund. */
  private def open(ctx: BlockchainContext, kind: Kind): W = withTerm(world(ctx, kind), 4, ctx.getHeight + 1500L)
  private def later(ctx: BlockchainContext): Int = ctx.getHeight + 1010

  /** The four test keys in one prover. */
  private def everyone(ctx: BlockchainContext): ErgoProver = Seq(1001L, 2002L, 3003L, 4004L)
    .foldLeft(ctx.newProverBuilder())((b, k) => b.withDLogSecret(java.math.BigInteger.valueOf(k))).build()

  private def padded(u: UTXO): UTXO = u.setRegs(u.registers.take(1) :+ bytesValue(Array.fill(900)(7.toByte)): _*)

  for (kind <- kinds; k <- all) {
    property(s"cancel, ${k.name}: the owner's input and a refund of everything sign; contents sent elsewhere, short, stripped, untagged, padded or stamped 1000 blocks back are refused ($kind)") {
      withCtx { ctx =>
        val w = open(ctx, kind)
        val (p, h) = (k.owner(ctx), later(ctx))
        def cancel(edits: Edits, change: UTXO => UTXO, named: Int = 0): Tx = {
          val in = k.in(w, 3, edits)
          txAt(ctx, h, Seq(in.withCtxVar(0.toByte, int(named)), wallet(ctx, p, 9, ctx.getHeight, Seq(Token(junkId(1), 5L)))),
            Seq(change(cancelRefund(in, contractOf(p)))), p.getAddress)
        }
        ok(p, cancel(Nil, identity))
        ok(p, cancel(Nil, _.addValue(1L).setCreationHeight(h - 999)))
        val held = k.box(w).tokens
        val changes = Seq[(String, (String, String), UTXO => UTXO)](
          ("elsewhere", s"blake2b256(back.propositionBytes) == ${k.hash} &&" -> "true &&", _.setContract(otherTree(ctx))),
          ("1 nanoERG short", "back.value >= SELF.value &&" -> "true &&", _.subValue(1L)),
          ("a token more", anyTokens, u => u.setTokens(u.tokens :+ Token(junkId(1), 1L): _*)),
          ("another box's id", anyId, _.withRegNum(4, bytesValue(originOrderId))),
          ("R5 padded", "back.R5[Coll[Byte]].isDefined == false &&" -> "true &&", padded),
          ("stamped 1000 blocks back", "back.creationInfo._1 > HEIGHT - 1000 &&" -> "true &&", _.setCreationHeight(h - 1000))) ++
          (if (held.isEmpty) Nil else Seq[(String, (String, String), UTXO => UTXO)](("the tokens stripped", anyTokens, _.setTokens()))) ++
          held.filter(_.amount > 1L).map(t => (s"1 unit of ${t.id} short", anyTokens,
            (u: UTXO) => u.setTokens(u.tokens.map(x => if (x.id == t.id) Token(x.id, x.amount - 1L) else x): _*)))
        for ((name, edit, change) <- changes) withClue(s"$name: ") {
          refusal(p, cancel(Nil, change))
          ok(p, cancel(Seq(edit), change))
        }
        // Variable 0 naming no output, or none given.
        Seq(-1, 9).foreach(i => refusal(p, cancel(Nil, identity, named = i)))
        val in = k.in(w, 3)
        throwing(p, txAt(ctx, h, Seq(in, wallet(ctx, p, 9, ctx.getHeight)), Seq(cancelRefund(in, contractOf(p))), p.getAddress))
        // A refund in full, without an input of the owner: before its expiry nobody else sends the box back.
        val me = executor(ctx)
        no(me, txAt(ctx, h, Seq(in.withCtxVar(0.toByte, int(0)), wallet(ctx, me, 9, ctx.getHeight)), Seq(cancelRefund(in, contractOf(p))), me.getAddress))
      }
    }

    property(s"cancel, ${k.name}: one output is not the refund of two boxes of one owner, both open or one of them expired; two outputs are ($kind)") {
      withCtx { ctx =>
        val (p, h) = (k.owner(ctx), later(ctx))
        for (expired <- Seq(false, true)) withClue(s"the second expired: $expired: ") {
          val w = open(ctx, kind)
          val second = if (!expired) w else withTerm(w, 4, ctx.getHeight + 500L)
          def pair(edits: Edits): Seq[InputUTXO] = {
            val b = k.in(second, 5, edits)
            // An offer's expiry is its own R5(6).
            Seq(k.in(w, 3, edits), if (expired && k.name == offer.name)
              inputAt(b.toUTXO.withRegNum(5, longsValue(b.parseCollReg[Long](1).toSeq.updated(6, ctx.getHeight + 500L): _*)).setCreationHeight(ctx.getHeight), ctx, 5) else b)
          }
          val me = wallet(ctx, p, 9, ctx.getHeight)
          def once(edits: Edits, tag: Int): Tx = {
            val ins = pair(edits)
            val rest = ins(1 - tag)
            txAt(ctx, h, ins.map(_.withCtxVar(0.toByte, int(0))) :+ me,
              Seq(cancelRefund(ins(tag), contractOf(p)).addValue(minBox), UTXO(otherTree(ctx), rest.value - minBox, rest.tokens)), p.getAddress)
          }
          Seq(0, 1).foreach(t => refusal(p, once(Nil, t)))
          ok(p, once(Seq(anyId), 0))
          val ins = pair(Nil)
          ok(p, txAt(ctx, h, ins.zipWithIndex.map { case (in, i) => in.withCtxVar(0.toByte, int(i)) } :+ me, ins.map(cancelRefund(_, contractOf(p))), p.getAddress))
        }
      }
    }
  }

  for (kind <- kinds; k <- Seq(order, pricedOrder)) {
    property(s"cancel, ${k.name}: neither the collateral a repayment returns to the borrower nor its settlement is also the refund of their cancelled ${k.name}; in an output of its own that refund signs ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val h = l.at + 20
        val fee = w.terms(5)
        def both(edits: Edits, tag: InputUTXO => InputUTXO): Tx = {
          val in = k.in(w, 5, edits)
          // The bond gives back the order's collateral; with the expiry fee on top the box is as large as the order.
          fiRepayTx(w, l.bond, h, back = returned(w, l.bond).addValue(fee).withRegNum(4, bytesValue(tag(in).id.getBytes)),
            extraIns = Seq(in.withCtxVar(0.toByte, int(1))), extraOuts = Seq(UTXO(otherTree(ctx), in.value - fee, in.tokens)))
        }
        val p = borrower(ctx)
        refusal(p, both(Nil, _ => l.bond))
        refusal(p, both(Nil, in => in))
        ok(p, both(Seq(anyId), _ => l.bond))
        val in = k.in(w, 5)
        // Nor is the settlement at output 0, which stands at another script.
        refusal(p, fiRepayTx(w, l.bond, h, extraIns = Seq(in.withCtxVar(0.toByte, int(0))), extraOuts = Seq(cancelRefund(in, borrowerTree(ctx)))))
        ok(p, fiRepayTx(w, l.bond, h, extraIns = Seq(in.withCtxVar(0.toByte, int(2))), extraOuts = Seq(cancelRefund(in, borrowerTree(ctx)))))
      }
    }
  }

  for (kind <- kinds; k <- Seq(offer, request)) {
    property(s"cancel, ${k.name}: the unit a claim of the coupon pot leaves with its holder is not also the refund of their cancelled ${k.name}; in an output of its own that refund signs ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = payAt(born(w), dueOf(w, 0) - 100)
        val h = claimableAt(l.pot.get)
        val p = lender(ctx)
        def claim(in: InputUTXO, named: Int, outs: UTXO*): Tx = potClaimTx(w, l.pot.get, Seq(l.bond), h, home = l.unit, outs = outs,
          extraIns = Seq(in.withCtxVar(0.toByte, int(named)), wallet(ctx, p, 9, l.at)))
        def shared(edits: Edits, tag: InputUTXO => InputUTXO): Tx = {
          val in = k.in(w, 5, edits)
          claim(in, 1, UTXO(lenderTree(ctx), in.value, l.unit.tokens, Seq(bytesValue(tag(in).id.getBytes))),
            UTXO(otherTree(ctx), l.unit.value, in.tokens))
        }
        refusal(p, shared(Nil, _ => l.pot.get))
        refusal(p, shared(Nil, in => in))
        ok(p, shared(Seq(anyId, anyTokens), _ => l.pot.get))
        val in = k.in(w, 5)
        ok(p, claim(in, 2, UTXO(lenderTree(ctx), minBox, l.unit.tokens), cancelRefund(in, lenderTree(ctx))))
      }
    }

    property(s"cancel, ${k.name}: beside an input of the owner their other offer opens only its own cancel, so no delivery of a fill is a refund ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val f = fillOf(w)
        val both = everyone(ctx)
        val bid = offerOf(w)
        ok(both, offerFillTx(f, bid))
        val in = k.in(w, 5)
        val own = wallet(ctx, lender(ctx), 9, created(w))
        val tagged_ = f.unit.withRegNum(4, bytesValue(in.id.getBytes))
        for ((name, delivery, named) <- Seq(("the delivery", f.unit, 0), ("the delivery under the cancelled box's id", tagged_, 0), ("the continuation", f.unit, 3)))
          withClue(s"$name: ")(refusal(both, offerFillTx(f, bid, delivery = delivery, extra = Seq(in.withCtxVar(0.toByte, int(named)), own))))
        // The owner's input alone, with nothing else to cancel, stops the fill as well.
        refusal(both, offerFillTx(f, bid, extra = Seq(own)))
      }
    }
  }

  for (kind <- kinds) {
    property(s"cancel, share mint request: R8 or R9 malformed or missing, or no token in the box, and it still goes back to its owner ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val r = requestBox(w)
        def cancel(u: UTXO, edits: Edits = Nil): Tx = cancelTx(ctx, inputAt(u.setContract(mintWith(w, edits)), ctx, 3), lender(ctx), fillHeight(w))
        Seq("whole" -> r, "R8" -> r.withRegNum(8, utf8("x")), "R8 empty" -> r.withRegNum(8, longsValue()), "R9" -> r.withRegNum(9, utf8("x")),
          "no R8, R9" -> r.setRegs(r.registers.take(4): _*), "no token" -> r.setTokens()).foreach { case (n, u) => withClue(s"$n: ")(ok(lender(ctx), cancel(u))) }
        // Read without a default, a missing token stops the cancel too.
        throwing(lender(ctx), cancel(r.setTokens(), Seq("SELF.tokens.getOrElse(0, (SELF.id, 0L))" -> "SELF.tokens(0)")))
        // Such a request never mints.
        val in = inputAt(r.setTokens(), ctx, 4)
        no(executor(ctx), txAt(ctx, fillHeight(w), Seq(in), Seq(shareBox(w, in.id), freshVault(w, in).setTokens(Token(in.id, N + 1L))), executor(ctx).getAddress))
      }
    }

    property(s"share mint: the owner's share box holds the shares and no other token; without the rule a batcher adds one ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = fillHeight(w)
        def mint(edits: Edits, more: Token*): Tx = {
          val in = inputAt(requestBox(w).setContract(mintWith(w, edits)), ctx, 40)
          txAt(ctx, h, Seq(in, wallet(ctx, executor(ctx), 7, created(w), more)),
            Seq(shareBox(w, in.id).setTokens(Token(in.id, N) +: more: _*), freshVault(w, in)), executor(ctx).getAddress)
        }
        ok(executor(ctx), mint(Nil))
        refusal(executor(ctx), mint(Nil, Token(junkId(1), 1L)))
        ok(executor(ctx), mint(Seq("shareOut.tokens.size == 1 &&" -> "shareOut.tokens.size > 0 &&"), Token(junkId(1), 1L)))
      }
    }
  }
}
