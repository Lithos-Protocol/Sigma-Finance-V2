package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * How an FI bond ends: the settlement branch of FI_Standard_Bond and FI_Standard_Liquidation, with the bond's coupon
 * pot spent beside it. FiStandardBondSpec holds when each path is open; this spec holds what the settlement must
 * contain, and that a bond can be settled from every state its pot can be in.
 *
 * Up to 1000000 blocks after the start height ("the limit") a bond that has paid a coupon settles only together with
 * its pot. The settlement then holds the pot's whole content on top of what is owed without it.
 *
 * One rule, one test (`rule`): the contract refuses `bad`, accepts `good`, which differs from it in one thing, and
 * the contract compiled without the rule accepts `bad`. A rule whose absence only shuts out honest spends is shown
 * the other way round (`needed`): the contract accepts `good`, and without the rule refuses it. In those tests the
 * bond pins an always-true script as its pot's, so only the bond's own rules are left to refuse.
 */
class FiStandardSettlementSpec extends AnyPropSpec with FiStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardSpecBase.PotFloor

  private val kinds = Seq[Kind](TokenBond, ErgBond)
  private val open: Contract = Contract.SIGMA_TRUE
  private val junk: ErgoId = ErgoId.create("c3" * 32)
  private val SweepLimit: Int = 1000000

  // ─── boxes ────────────────────────────────────────────────────────────────

  private def at(w: W, paid: Long = 1L, last: Long = -1L, deadline: Long = 0L): InputUTXO = fiIn(w, fiBox(w, paid, last, deadline))

  /** A token bond with SigUSD among its collateral: the settlement and the return box each have a SigUSD entry of their own. */
  private def sigCollateral(ctx: BlockchainContext, kind: Kind): W =
    if (kind == ErgBond) world(ctx, kind) else world(ctx, kind, collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 1000L)))

  /** The first height at which a paid bond may settle without its pot. */
  private def limit(w: W): Int = w.start + SweepLimit
  /** A height at which the bond with coupon 0 paid can be repaid, and the first at which it can be liquidated. */
  private def calm(w: W): Int = w.due(0) + 50
  private def missed(w: W): Int = w.due(1) + grace

  /** The pot's coupons taken out of `u`, in the repayment asset. */
  private def less(w: W, u: UTXO, n: Long): UTXO =
    if (w.erg) u.subValue(n)
    else u.setTokens(u.tokens.flatMap(t => if (t.id != SigUSD) Seq(t) else if (t.amount > n) Seq(Token(SigUSD, t.amount - n)) else Nil): _*)
  private def more(w: W, u: UTXO, n: Long): UTXO =
    if (w.erg) u.addValue(n) else u.setTokens(u.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + n) else t): _*)

  private def withJunk(w: W, h: Int, by: ErgoProver): InputUTXO = wallet(w.ctx, by, 12, h, Seq(Token(junk, 5000L)))
  private def plusJunk(u: UTXO): UTXO = u.setTokens(u.tokens :+ Token(junk, 1L): _*)

  private def stood(w: W, b: InputUTXO): InputUTXO = standingPot(w, b).get

  // ═══ THE SWEEP, ON THE REAL CONTRACTS ═════════════════════════════════════

  for (kind <- kinds) {
    property(s"repay ($kind): the settlement holds the repayment, the fee reserve and the pot's whole content; the pot's NFT is burned") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w)
        val signed = ok(borrower(ctx), fiRepayTx(w, b, calm(w)))
        val vault = spendOutput(signed, 0)
        vault.value shouldBe batchingFee + PotFloor + (if (w.erg) owedAt(b, calm(w)) + w.coupon else minBox)
        vault.tokens shouldBe Token(bondAsset, 2L) +: (if (w.erg) Nil else Seq(Token(SigUSD, owedAt(b, calm(w)) + w.coupon)))
        spendOutput(signed, 1).value shouldBe w.collateralErg
        (0 until signed.getOutputsToSpend.size).flatMap(i => spendOutput(signed, i).tokens).exists(_.id == potNft) shouldBe false
        ok(lender(ctx), burnUnitsTx(w, vault, calm(w) + 1, calm(w)))
      }
    }

    property(s"liquidate ($kind): the settlement holds the collateral and the pot's whole content; the liquidator keeps the fee reserve alone") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w)
        val signed = ok(executor(ctx), fiLiquidateTx(w, b, missed(w)))
        val vault = spendOutput(signed, 0)
        vault.value shouldBe w.collateralErg + PotFloor + (if (w.erg) w.coupon else 0L)
        vault.tokens shouldBe w.tokens ++ (if (w.erg) Nil else Seq(Token(SigUSD, w.coupon)))
        // Output 1 is the miner fee, output 2 the liquidator's change.
        spendOutput(signed, 2).value shouldBe batchingFee - Parameters.MinFee
        spendOutput(signed, 2).tokens shouldBe empty
        println(s"FICOST|settlement $kind|repayment with sweep=${ok(borrower(ctx), fiRepayTx(w, b, calm(w))).getCost}|" +
          s"liquidation with sweep=${signed.getCost}|repayment, no pot=${ok(borrower(ctx), fiRepayTx(w, at(w, paid = 0L), w.due(0))).getCost}|" +
          s"liquidation, no pot=${ok(executor(ctx), fiLiquidateTx(w, at(w, paid = 0L), w.due(0) + grace)).getCost}")
        // With SigUSD in the collateral, the coupons go on top of that entry.
        val sw = sigCollateral(ctx, kind)
        val swept = spendOutput(ok(executor(ctx), fiLiquidateTx(sw, at(sw), missed(sw))), 0)
        sigUsd(swept.tokens) shouldBe sigUsd(sw.collateral) + (if (w.erg) 0L else w.coupon)
        swept.tokens.size shouldBe sw.tokens.size
        ok(lender(ctx), burnUnitsTx(w, vault, missed(w) + 1, missed(w)))
      }
    }

    property(s"repay ($kind): coupons sent to the borrower's return box, or kept by whoever repays, are refused; so is one unit short of the debt plus the pot") {
      withCtx { ctx =>
        // The return box has a SigUSD entry of its own here, so its shape refuses nothing.
        val w = sigCollateral(ctx, kind)
        val b = at(w)
        val h = calm(w)
        val full = onTop(repaid(w, b, h), Seq(stood(w, b)))
        ok(borrower(ctx), fiRepayTx(w, b, h, settle = full))
        no(borrower(ctx), fiRepayTx(w, b, h, settle = less(w, full, w.coupon), back = more(w, returned(w, b), w.coupon)))
        // The repayment alone: the coupons end in the payer's change, the borrower's or a third party's.
        no(borrower(ctx), fiRepayTx(w, b, h, settle = less(w, full, w.coupon)))
        ok(other(ctx), fiRepayTx(w, b, h, settle = full, payer = other(ctx)))
        no(other(ctx), fiRepayTx(w, b, h, settle = less(w, full, w.coupon), payer = other(ctx)))
        no(borrower(ctx), fiRepayTx(w, b, h, settle = less(w, full, 1L)))
        // The pot's nanoERG is part of the sum for a token bond too.
        no(borrower(ctx), fiRepayTx(w, b, h, settle = full.subValue(1L)))
        // More than owed is accepted.
        ok(borrower(ctx), fiRepayTx(w, b, h, settle = more(w, full, 1L)))
      }
    }

    property(s"liquidate ($kind): coupons kept by the liquidator are refused, one unit of them or all; so is a token the bond and the pot did not hold") {
      withCtx { ctx =>
        // A token bond's SigUSD collateral is worth more than the coupons, so the pot's own rule is met without them.
        val w = sigCollateral(ctx, kind)
        val b = at(w)
        val h = missed(w)
        val full = onTop(proceeds(w, b), Seq(stood(w, b)))
        ok(executor(ctx), fiLiquidateTx(w, b, h, out = full))
        no(executor(ctx), fiLiquidateTx(w, b, h, out = less(w, full, w.coupon)))
        no(executor(ctx), fiLiquidateTx(w, b, h, out = less(w, full, 1L)))
        no(executor(ctx), fiLiquidateTx(w, b, h, out = full.subValue(1L)))
        ok(executor(ctx), fiLiquidateTx(w, b, h, out = full, extraIns = Seq(withJunk(w, h, executor(ctx)))))
        no(executor(ctx), fiLiquidateTx(w, b, h, out = plusJunk(full), extraIns = Seq(withJunk(w, h, executor(ctx)))))
      }
    }

    property(s"settle ($kind): the pot's NFT must burn, and below the limit the pot must be there") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w)
        ok(borrower(ctx), fiRepayTx(w, b, calm(w)))
        no(borrower(ctx), fiRepayTx(w, b, calm(w), burnNft = false))
        no(borrower(ctx), fiRepayTx(w, b, calm(w), pots = Seq.empty))
        ok(executor(ctx), fiLiquidateTx(w, b, missed(w)))
        no(executor(ctx), fiLiquidateTx(w, b, missed(w), burnNft = false))
        no(executor(ctx), fiLiquidateTx(w, b, missed(w), pots = Seq.empty))
        // Bringing the pot's worth from elsewhere does not stand in for the pot.
        val funds = wallet(ctx, borrower(ctx), 12, calm(w), Seq(Token(SigUSD, 100L)))
        no(borrower(ctx), fiRepayTx(w, b, calm(w), pots = Seq.empty, settle = onTop(repaid(w, b, calm(w)), Seq(stood(w, b))), extraIns = Seq(funds)))
      }
    }
  }

  property("settle: the SigUSD entry has one place: after the reserve at repayment, after all the collateral at liquidation") {
    withCtx { ctx =>
      val w = world(ctx)
      val b = at(w)
      val r = onTop(repaid(w, b, calm(w)), Seq(stood(w, b)))
      ok(borrower(ctx), fiRepayTx(w, b, calm(w), settle = r))
      no(borrower(ctx), fiRepayTx(w, b, calm(w), settle = r.setTokens(r.tokens.reverse: _*)))
      val l = onTop(proceeds(w, b), Seq(stood(w, b)))
      ok(executor(ctx), fiLiquidateTx(w, b, missed(w), out = l))
      no(executor(ctx), fiLiquidateTx(w, b, missed(w), out = l.setTokens(l.tokens(0), l.tokens(2), l.tokens(1))))
    }
  }

  // ═══ EVERY STATE SETTLES ══════════════════════════════════════════════════
  // One test per state a bond and its pot can be in: each ends in an accepted settlement.

  /** Both settlements of a bond with coupon 0 paid and pot `p`, on the real contracts. */
  private def settles(w: W, p: InputUTXO): Unit = {
    ok(borrower(w.ctx), fiRepayTx(w, at(w), calm(w), pots = Seq(p)))
    ok(executor(w.ctx), fiLiquidateTx(w, at(w), missed(w), pots = Seq(p)))
  }
  private def pot1(w: W, coupons: Long = -1L, extraErg: Long = 0L, claimed: Long = 0L): InputUTXO =
    potIn(w, potBox(w, coupons = coupons, extraErg = extraErg, claimed = claimed), w.due(0) - 10)

  for (kind <- kinds) {
    property(s"state ($kind), no coupon paid: there is no pot, and the bond is repaid and liquidated without one") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w, paid = 0L)
        ok(borrower(ctx), fiRepayTx(w, b, w.due(0) - 10))
        ok(executor(ctx), fiLiquidateTx(w, b, w.due(0) + grace))
        ok(executor(ctx), fiLiquidateTx(w, b, limit(w) - 1))
        ok(executor(ctx), fiLiquidateTx(w, b, limit(w)))
      }
    }

    property(s"state ($kind), nothing uncollected in the pot: repaid and liquidated, the settlement 1000000 nanoERG heavier and no token longer") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val empty = pot1(w, coupons = 0L, claimed = 1L)
        empty.tokens.size shouldBe 1
        settles(w, empty)
        val vault = spendOutput(ok(executor(ctx), fiLiquidateTx(w, at(w), missed(w), pots = Seq(empty))), 0)
        vault.tokens shouldBe w.tokens
        vault.value shouldBe w.collateralErg + PotFloor
      }
    }

    property(s"state ($kind), inside the claim windows before a miss, a cure deadline and maturity: repaid while a claim is shut; liquidated once a deadline passes") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val d = w.due(0) + 100
        val m = w.maturity.toInt
        val open3 = at(w, paid = 3L)
        // (the bond, a height inside the window, the height its deadline falls at)
        Seq[(String, InputUTXO, Int, Int)](
          ("before the miss", at(w), missed(w) - 1, missed(w)),
          ("before the cure deadline", at(w, last = 0L, deadline = d.toLong), d - 1, d),
          ("before maturity", open3, m - 1, m),
          ("before maturity, 720 blocks", open3, m - 720, m)
        ).foreach { case (name, b, inside, end) =>
          withClue(s"$name: ") {
            no(lender(ctx), potClaimTx(w, stood(w, b), Seq(b), inside, home = unit(ctx, w.start)))
            ok(borrower(ctx), fiRepayTx(w, b, inside))
            no(executor(ctx), fiLiquidateTx(w, b, inside))
            ok(executor(ctx), fiLiquidateTx(w, b, end))
          }
        }
        // Liquidatable through a missed coupon, 100 blocks before maturity.
        ok(executor(ctx), fiLiquidateTx(w, at(w), m - 100))
      }
    }

    property(s"state ($kind), nanoERG or coupon tokens added to the pot: settled with the addition in the settlement") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val (more1, more2) = (pot1(w, extraErg = 3000000000L), pot1(w, coupons = w.coupon + 7L))
        Seq(more1, more2).foreach { p =>
          settles(w, p)
          // The addition cannot be kept: the settlement of the pot as it was is short.
          no(borrower(ctx), fiRepayTx(w, at(w), calm(w), pots = Seq(p), settle = onTop(repaid(w, at(w), calm(w)), Seq(pot1(w)))))
          no(executor(ctx), fiLiquidateTx(w, at(w), missed(w), pots = Seq(p), out = onTop(proceeds(w, at(w)), Seq(pot1(w)))))
        }
      }
    }

    property(s"state ($kind), a token of someone else's: no carrier can put one in the pot, so none is there to settle with") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.due(0) + 5
        val p = pot1(w)
        def record(out: UTXO): Tx = recordTx(w, at(w), h, 0L, extraIns = Seq(p, withJunk(w, h - 10, executor(ctx))), extraOuts = Seq(out))
        no(executor(ctx), record(plusJunk(potNext(w, p))))
        val signed = ok(executor(ctx), record(potNext(w, p)))
        ok(borrower(ctx), fiRepayTx(w, spendOutput(signed, 0), h + 1, pots = Seq(spendOutput(signed, 1))))
      }
    }

    property(s"state ($kind), a claim included before the settlement: rebuilt on the pot the claim left, it settles") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        def claimed(h: Int): InputUTXO = spendOutput(ok(lender(ctx), potClaimTx(w, pot1(w), Seq(at(w)), h)), 0)
        ok(borrower(ctx), fiRepayTx(w, at(w), calm(w), pots = Seq(claimed(calm(w)))))
        ok(executor(ctx), fiLiquidateTx(w, at(w), missed(w), pots = Seq(claimed(missed(w)))))
      }
    }

    property(s"state ($kind), liquidatable: repayment is refused with the pot or without; the liquidation takes the pot") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        no(borrower(ctx), fiRepayTx(w, at(w), missed(w)))
        no(borrower(ctx), fiRepayTx(w, at(w), missed(w), pots = Seq.empty))
        ok(executor(ctx), fiLiquidateTx(w, at(w), missed(w)))
      }
    }

    property(s"state ($kind), around the limit: the block before it the pot is required, from it on the pot may be left out, and brought along it is swept whole") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w)
        val l = limit(w)
        ok(executor(ctx), fiLiquidateTx(w, b, l - 1))
        no(executor(ctx), fiLiquidateTx(w, b, l - 1, pots = Seq.empty))
        ok(executor(ctx), fiLiquidateTx(w, b, l))
        ok(executor(ctx), fiLiquidateTx(w, b, l, pots = Seq.empty))
        ok(executor(ctx), fiLiquidateTx(w, b, l + 5000000, pots = Seq.empty))
        no(executor(ctx), fiLiquidateTx(w, b, l, out = less(w, onTop(proceeds(w, b), Seq(stood(w, b))), 1L)))
        // The order caps a bond's life at 788400 blocks, so only a bond made by hand is still repayable at the limit.
        val lw = world(ctx, kind, life = SweepLimit + 1000L)
        val lb = at(lw, paid = 3L)
        ok(borrower(ctx), fiRepayTx(lw, lb, l - 1))
        no(borrower(ctx), fiRepayTx(lw, lb, l - 1, pots = Seq.empty))
        ok(borrower(ctx), fiRepayTx(lw, lb, l))
        ok(borrower(ctx), fiRepayTx(lw, lb, l, pots = Seq.empty))
        no(borrower(ctx), fiRepayTx(lw, lb, l, settle = repaid(lw, lb, l)))
      }
    }

    property(s"state ($kind), a pot created at the start height: it is 51200 blocks short of the rent age at the limit, and is swept") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        // The earliest Pay is at the start height, and a pot is stamped at most 15 blocks before its Pay.
        val first = ok(borrower(ctx), payTx(w, at(w, paid = 0L), w.start))
        no(borrower(ctx), payTx(w, at(w, paid = 0L), w.start - 1, next = paid(w, at(w, paid = 0L), w.start)))
        val (b, p) = (spendOutput(first, 0), spendOutput(first, 1))
        p.input.getCreationHeight shouldBe w.start
        (limit(w) - (w.start - 15)) should be < 1051200
        ok(executor(ctx), fiLiquidateTx(w, b, limit(w) - 1, pots = Seq(p)))
      }
    }

    property(s"state ($kind), settled after the limit without the pot: what is left there opens to nobody by the settlement, and never to the borrower") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = limit(w) + 5
        val b = at(w)
        val p = pot1(w)
        val vault = spendOutput(ok(executor(ctx), fiLiquidateTx(w, b, h, pots = Seq.empty)), 0)
        // The settlement box is not the bond: no claim, no carry and no sweep.
        no(lender(ctx), potClaimTx(w, p, Seq(vault), h + 1, potOut = claimedPot(p, 1L), home = unit(ctx, h - 50)))
        def beside(q: InputUTXO, outs: Seq[UTXO], burn: Seq[Token]): Tx =
          txAt(ctx, h + 1, Seq(vault, q, unit(ctx, h - 50)), UTXO(lenderTree(ctx), minBox) +: outs, lender(ctx).getAddress, burn = Token(bondAsset, 3L) +: burn)
        ok(lender(ctx), burnUnitsTx(w, vault, h + 1, h - 50))
        poolRefuses(lender(ctx), w, p)(q => beside(q, Nil, Seq(q.tokens.head)))
        poolRefuses(lender(ctx), w, p)(q => beside(q, Seq(potNext(w, q)), Nil))
        poolRefuses(borrower(ctx), w, p)(q => takeTx(w, q, h + 1))
        // Before the bond settles the unit's holder can still claim, at any height.
        ok(lender(ctx), potClaimTx(w, p, Seq(b), h, home = unit(ctx, h - 50)))
      }
    }
  }

  property("state (ErgBond), a pot worth less than 1000000 nanoERG: settled with all of it, before the limit and after") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val thin = potIn(w, potBox(w, coupons = 0L, claimed = 1L).setValue(600000L), w.due(0) - 10)
      settles(w, thin)
      ok(executor(ctx), fiLiquidateTx(w, at(w), limit(w) + 1, pots = Seq(thin)))
      no(executor(ctx), fiLiquidateTx(w, at(w), limit(w) + 1, pots = Seq(thin), out = proceeds(w, at(w)).addValue(599999L)))
    }
  }

  // ═══ ONLY THE BOND'S OWN POT ══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"settle ($kind): no other box takes the pot's place, and beside the pot none adds to what is owed or counts toward it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        // The bond pins an always-true script as its pot's and an always-true expression: every refusal is the bond's.
        val any = alwaysTrue(ctx)
        val b = fiIn(w, fiBox(w, paid = 1L, liq = any).setContract(FiStandardSpecBase.bondVariant(ctx, repaymentBytes(w), open)))
        val own = openPot(w, b)
        val me = borrower(ctx)
        def repay(ps: Seq[InputUTXO], over: Seq[InputUTXO], burn: Seq[Token]): Tx =
          fiRepayTx(w, b, calm(w), pots = ps, settle = onTop(repaid(w, b, calm(w)), over), burnNft = false, burn = burn)
        def liquidate(ps: Seq[InputUTXO], over: Seq[InputUTXO], burn: Seq[Token]): Tx =
          fiLiquidateTx(w, b, missed(w), pots = ps, out = onTop(proceeds(w, b), over), ran = any, burnNft = false, burn = burn, by = me)
        val nft = Seq(own.tokens.head)
        ok(me, repay(Seq(own), Seq(own), nft))
        ok(me, liquidate(Seq(own), Seq(own), nft))
        notThePot(w, open).foreach { case (name, box) =>
          withClue(s"$name: ") {
            no(me, repay(Seq(box), Seq(box), Nil))
            no(me, liquidate(Seq(box), Seq(box), Nil))
            // Listed before the pot, it neither is counted nor hides the pot.
            ok(me, repay(Seq(box, own), Seq(own), nft))
            ok(me, liquidate(Seq(box, own), Seq(own), nft))
            no(me, repay(Seq(box, own), Nil, nft))
          }
        }
        // The NFT in a box at another script: gone from the pot script, it is no pot.
        val moved = potIn(w, potBox(w, contract = borrowerTree(ctx)), w.start)
        no(me, repay(Seq(moved), Seq(moved), nft))
        no(me, liquidate(Seq(moved), Seq(moved), nft))
      }
    }

    property(s"liquidation expression ($kind): it counts the one input holding the pot's NFT, wherever it stands, and no box that resembles it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = at(w)
        val me = borrower(ctx)
        // After the limit the bond asks for no pot, so only the expression is left to count or not.
        val h = limit(w) + 5
        def tx(ins: Seq[InputUTXO], over: Seq[InputUTXO], burn: Seq[Token]): Tx =
          fiLiquidateTx(w, b, h, pots = ins, out = onTop(proceeds(w, b), over), burnNft = false, burn = burn, by = me)
        notThePot(w, open).foreach { case (name, box) => withClue(s"$name: ")(ok(me, tx(Seq(box), Nil, Nil))) }
        // Behind other boxes the pot is still found, and its content still owed. At any script: the NFT is what counts.
        val filler = wallet(ctx, me, 15, h - 50)
        val held = potIn(w, potBox(w, contract = open), w.start)
        ok(me, tx(Seq(filler, held), Seq(held), Seq(held.tokens.head)))
        no(me, tx(Seq(filler, held), Nil, Seq(held.tokens.head)))
      }
    }
  }

  // ═══ ONE RULE AT A TIME: THE BOND ═════════════════════════════════════════

  private type Build = (W, InputUTXO) => Tx
  private type By = BlockchainContext => ErgoProver
  private val payer: By = borrower(_)
  private val stranger: By = executor(_)
  private val third: By = other(_)

  /** The pot of `b` at an always-true script, holding every coupon paid. */
  private def openPot(w: W, b: InputUTXO): InputUTXO = standingPot(w, b).get.toUTXO match {
    case u => potIn(w, u.setContract(open), w.start, index = 13)
  }
  private def openPots(w: W, b: InputUTXO): Seq[InputUTXO] = if (r9(b)(3) >= 1L) Seq(openPot(w, b)) else Nil

  /** The bond of a rule test: coupon 0 paid, an always-true liquidation expression. */
  private val onePaid: W => UTXO = w => fiBox(w, paid = 1L, liq = alwaysTrue(w.ctx))
  private val nonePaid: W => UTXO = w => fiBox(w, liq = alwaysTrue(w.ctx))
  private def termed(i: Int, v: W => Long): W => UTXO = w => fiBox(w, paid = 1L, liq = alwaysTrue(w.ctx), terms = w.terms.updated(i, v(w)))

  private def loose(w: W, box: W => UTXO, edits: Seq[(String, String)]): InputUTXO =
    fiIn(w, box(w).setContract(FiStandardSpecBase.bondVariant(w.ctx, repaymentBytes(w), open, edits: _*)))

  private def rule(title: String, ks: Seq[Kind], by: By, box: W => UTXO, edits: (String, String)*)(good: Build)(bad: Build): Unit =
    for (kind <- ks) property(s"$title ($kind)") {
      withCtx { ctx =>
        val w = sigCollateral(ctx, kind)
        no(by(ctx), bad(w, loose(w, box, Nil)))
        ok(by(ctx), good(w, loose(w, box, Nil)))
        ok(by(ctx), bad(w, loose(w, box, edits)))
      }
    }
  private def needed(title: String, ks: Seq[Kind], by: By, box: W => UTXO, edits: (String, String)*)(good: Build): Unit =
    for (kind <- ks) property(s"$title ($kind)") {
      withCtx { ctx =>
        val w = sigCollateral(ctx, kind)
        ok(by(ctx), good(w, loose(w, box, Nil)))
        no(by(ctx), good(w, loose(w, box, edits)))
      }
    }

  /** A repayment at a calm height; `s` and `r` change the settlement and the return box. */
  private def repay(s: (W, UTXO) => UTXO = (_, u) => u, r: (W, UTXO) => UTXO = (_, u) => u, pot: Boolean = true, by: By = payer,
                    burn: Seq[Token] = Nil, h: W => Int = calm, funds: W => Seq[InputUTXO] = _ => Nil): Build = (w, b) => {
    val ps = if (pot) openPots(w, b) else Nil
    fiRepayTx(w, b, h(w), settle = s(w, onTop(repaid(w, b, h(w)), ps)), back = r(w, returned(w, b)), payer = by(w.ctx), pots = ps, burn = burn,
      payerCreated = h(w) - 30, extraIns = funds(w))
  }
  private def liquidate(s: (W, UTXO) => UTXO = (_, u) => u, pot: Boolean = true, h: W => Int = missed, ran: By => Contract = null,
                        expr: BlockchainContext => Contract = alwaysTrue(_), burn: Seq[Token] = Nil): Build = (w, b) => {
    val ps = if (pot) openPots(w, b) else Nil
    fiLiquidateTx(w, b, h(w), out = s(w, onTop(proceeds(w, b), ps)), ran = expr(w.ctx), pots = ps, burn = burn)
  }

  private val R = "!liquidatable && swept &&"
  private val L = "liquidatable && swept &&\n                        blake2b256(liquidationScript.get)"
  private val Presence = "val swept = potIns.size == 1 || paid == 0L || height >= lender(1) + 1000000L"

  rule("rule, repay: below the limit the pot is spent", kinds, payer, onePaid, R -> "!liquidatable &&")(repay())(repay(pot = false))
  rule("rule, liquidate: below the limit the pot is spent", kinds, stranger, onePaid,
    L -> "liquidatable &&\n                        blake2b256(liquidationScript.get)")(liquidate())(liquidate(pot = false))
  needed("rule, settle: with its pot the bond settles below the limit", kinds, stranger, onePaid,
    Presence -> "val swept = paid == 0L || height >= lender(1) + 1000000L")(liquidate())
  needed("rule, settle: a bond that never paid needs no pot", kinds, stranger, nonePaid,
    Presence -> "val swept = potIns.size == 1 || height >= lender(1) + 1000000L")(liquidate())
  needed("rule, settle: from the limit on a bond settles without its pot", kinds, stranger, onePaid,
    Presence -> "val swept = potIns.size == 1 || paid == 0L")(liquidate(pot = false, h = limit))
  rule("rule, settle: the limit is 1000000 blocks after the start, not a block less", kinds, stranger, onePaid,
    "lender(1) + 1000000L" -> "lender(1) + 999999L")(liquidate(pot = false, h = limit))(liquidate(pot = false, h = limit(_) - 1))

  private def swapped(p: W => InputUTXO): Build = (w, b) =>
    fiRepayTx(w, b, calm(w), pots = Seq(p(w)), settle = onTop(repaid(w, b, calm(w)), Seq(p(w))), payerCreated = calm(w) - 30)
  rule("rule, settle: the pot is the box holding the NFT that R4 names, not another box at the pot script", kinds, payer, onePaid,
    "b.tokens(0)._1 == potId &&\n            blake2b256(b.propositionBytes)" -> "blake2b256(b.propositionBytes)")(repay())(
    swapped(w => potIn(w, potBox(w, nft = otherNft, contract = open), w.start)))
  rule("rule, settle: the pot is at the pot script", kinds, payer, onePaid,
    "b.tokens(0)._1 == potId &&\n            blake2b256(b.propositionBytes) == CONST_COUPON_VAULT_HASH" -> "b.tokens(0)._1 == potId")(repay())(
    swapped(w => potIn(w, potBox(w, contract = borrowerTree(w.ctx)), w.start)))
  needed("rule, settle: inputs holding no token are passed over in the search for the pot", kinds, payer, onePaid,
    "b.tokens.size > 0 && b.tokens(0)._1 == potId" -> "b.tokens(0)._1 == potId")(
    repay(funds = w => Seq(wallet(w.ctx, borrower(w.ctx), 12, calm(w) - 30))))

  // The settlement box, both paths.
  rule("rule, repay: the settlement is at the bond vault script", kinds, payer, onePaid,
    "blake2b256(settlement.propositionBytes) == CONST_VAULT_HASH &&" -> "true &&")(repay())(repay(s = (w, u) => u.setContract(borrowerTree(w.ctx))))
  rule("rule, liquidate: the settlement is at the bond vault script", kinds, stranger, onePaid,
    "blake2b256(settlement.propositionBytes) == CONST_VAULT_HASH &&" -> "true &&")(liquidate())(liquidate(s = (w, u) => u.setContract(contractOf(executor(w.ctx)))))
  rule("rule, repay: the settlement box is checked at all", kinds, payer, onePaid,
    "(!early || deadline > 0L) &&\n                            toVault &&" -> "(!early || deadline > 0L) &&")(repay())(
    repay(s = (w, u) => u.setContract(borrowerTree(w.ctx))))
  rule("rule, liquidate: the settlement box is checked at all", kinds, stranger, onePaid,
    "toVault &&\n                        settlement.R5[Byte].get == 1.toByte" -> "settlement.R5[Byte].get == 1.toByte")(liquidate())(
    liquidate(s = (w, u) => u.setContract(contractOf(executor(w.ctx)))))
  private def oneUnit(u: UTXO): UTXO = u.setTokens(u.tokens.updated(0, Token(bondAsset, 1L)): _*)
  rule("rule, repay: both reserve units go to the settlement", kinds, payer, onePaid, "settlement.tokens(0) == SELF.tokens(0) &&" -> "true &&")(
    repay())(repay(s = (_, u) => oneUnit(u)))
  rule("rule, liquidate: both reserve units go to the settlement", kinds, stranger, onePaid, "settlement.tokens(0) == SELF.tokens(0) &&" -> "true &&")(
    liquidate())(liquidate(s = (_, u) => oneUnit(u)))
  private def tag(v: Array[Byte]): (W, UTXO) => UTXO = (_, u) => u.withRegNum(4, bytesValue(v))
  rule("rule, settle: the settlement's R4 is this bond's id", kinds, payer, onePaid, "settlement.R4[Coll[Byte]].get == SELF.id &&" -> "true &&")(
    repay())(repay(s = tag(originOrderId)))
  rule("rule, settle: the settlement is stamped at HEIGHT - 15 or later", kinds, payer, onePaid, "settlement.creationInfo._1 >= HEIGHT - 15 &&" -> "true &&")(
    repay(s = (w, u) => u.setCreationHeight(calm(w) - 15)))(repay(s = (w, u) => u.setCreationHeight(calm(w) - 16)))
  rule("rule, settle: the settlement has no R6", kinds, payer, onePaid, "settlement.creationInfo._1 >= HEIGHT - 15 &&\n                    settlement.R6[Coll[Byte]].isDefined == false" ->
    "settlement.creationInfo._1 >= HEIGHT - 15")(repay())(repay(s = (_, u) => u.setRegs(u.registers :+ bytesValue(Array.fill[Byte](1000)(7)): _*)))

  // Liquidation.
  rule("rule, liquidate: the bond is liquidatable", kinds, stranger, onePaid,
    L -> "swept &&\n                        blake2b256(liquidationScript.get)")(liquidate())(liquidate(h = missed(_) - 1))
  rule("rule, liquidate: the expression run is the one R8 names", kinds, stranger, w => fiBox(w, paid = 1L, liq = alwaysTrue(w.ctx)),
    "blake2b256(liquidationScript.get) == SELF.R8[Coll[Byte]].get &&" -> "true &&")(liquidate())(liquidate(expr = c => fi(c).payout))
  rule("rule, liquidate: the settlement is marked 1", kinds, stranger, onePaid,
    "toVault &&\n                        settlement.R5[Byte].get == 1.toByte" -> "toVault")(liquidate())(
    liquidate(s = (_, u) => u.withRegNum(5, ErgoValue.of(0.toByte))))
  rule("rule, liquidate: the expression's verdict counts", kinds, stranger, w => fiBox(w, paid = 1L),
    "sigmaProp(liquidated) && executeFromVar[SigmaProp](0)" -> "sigmaProp(liquidated)")(
    liquidate(expr = c => fi(c).payout))(liquidate(expr = c => fi(c).payout, s = (_, u) => u.subValue(1L)))

  // Repayment: the sums.
  private val Net = "settlement.value - fee - potErg"
  private val ErgPaid = "settlement.value >= fee + potErg && net >= borrower(2)"
  rule("rule, repay: the pot's nanoERG goes on top", kinds, payer, onePaid, Net -> "settlement.value - fee")(repay())(repay(s = (_, u) => u.subValue(1L)))
  rule("rule, repay: the fee reserve goes on top", Seq(ErgBond), payer, onePaid, Net -> "settlement.value - potErg")(repay())(repay(s = (_, u) => u.subValue(1L)))
  rule("rule, repay: the pot's coupon tokens go on top", Seq(TokenBond), payer, onePaid,
    "settlement.tokens(1)._2 - potTok >= repayment" -> "settlement.tokens(1)._2 >= repayment")(repay())(repay(s = (w, u) => less(w, u, 1L)))
  // Only a bond made by hand has a negative floor; the order refuses it.
  rule("rule, repay: whatever the floor in R6(2), the settlement holds the fee reserve and the pot's nanoERG", Seq(TokenBond), payer, termed(2, _ => -1000L),
    ErgPaid -> "net >= borrower(2)")(
    repay(s = (_, u) => u.setValue(batchingFee + PotFloor)))(repay(s = (_, u) => u.setValue(batchingFee + PotFloor - 1L)))
  rule("rule, repay: the settlement holds the floor in R6(2) besides", Seq(TokenBond), payer, onePaid,
    ErgPaid -> "settlement.value >= fee + potErg")(repay())(repay(s = (_, u) => u.subValue(1L)))
  rule("rule, repay: an ERG bond's settlement holds the repayment, whatever the floor in R6(2)", Seq(ErgBond), payer, termed(2, _ => 1000000L),
    "settlement.tokens.size == 1 && net >= repayment" -> "settlement.tokens.size == 1")(repay())(repay(s = (_, u) => u.subValue(1L)))
  private def junkFunds(by: By): W => Seq[InputUTXO] = w => Seq(withJunk(w, calm(w) - 30, by(w.ctx)))
  rule("rule, repay: an ERG bond's settlement holds no token but the reserve", Seq(ErgBond), payer, onePaid,
    "settlement.tokens.size == 1 && net >= repayment" -> "net >= repayment")(repay(funds = junkFunds(payer)))(
    repay(s = (_, u) => plusJunk(u), funds = junkFunds(payer)))
  rule("rule, repay: a token bond's settlement holds no token but the reserve and the repayment", Seq(TokenBond), payer, onePaid,
    "settlement.tokens.size == 2 &&" -> "true &&")(repay(funds = junkFunds(payer)))(repay(s = (_, u) => plusJunk(u), funds = junkFunds(payer)))
  rule("rule, repay: the repayment is in the repayment token", Seq(TokenBond), payer, onePaid, "settlement.tokens(1)._1 == repaymentToken &&" -> "true &&")(
    repay(funds = junkFunds(payer)))(repay(s = (_, u) => u.setTokens(u.tokens.head, Token(junk, u.tokens(1).amount)), funds = junkFunds(payer)))
  rule("rule, repay: the repayment is whole", Seq(TokenBond), payer, onePaid, "settlement.tokens(1)._2 - potTok >= repayment" -> "true")(
    repay())(repay(s = (w, u) => less(w, u, 1L)))

  // Repayment: the rest.
  rule("rule, repay: refused once the bond is liquidatable", kinds, payer, onePaid, R -> "swept &&")(repay(h = missed(_) - 1))(repay(h = missed))
  rule("rule, repay: the settlement is marked 0", kinds, payer, onePaid, "settlement.R5[Byte].get == 0.toByte &&" -> "true &&")(repay())(
    repay(s = (_, u) => u.withRegNum(5, ErgoValue.of(1.toByte))))
  rule("rule, repay: the collateral returns to the borrower's script", kinds, third, onePaid,
    "blake2b256(returnBox.propositionBytes) == borrowerHash &&" -> "true &&")(repay(by = third))(repay(r = (w, u) => u.setContract(otherTree(w.ctx)), by = third))
  rule("rule, repay: the return box's R4 is this bond's id", kinds, payer, onePaid, "returnBox.R4[Coll[Byte]].get == SELF.id &&" -> "true &&")(
    repay())(repay(r = tag(originOrderId)))
  rule("rule, repay: the return box has no more token entries than the collateral", Seq(ErgBond), payer, w => fiBox(w, paid = 1L, tokens = w.tokens.take(1)),
    "returnBox.tokens.size <= collateral.size &&" -> "true &&", "otherReturned == otherCollateral &&" -> "true &&")(
    repay(r = (_, u) => u.setTokens(), funds = junkFunds(payer)))(
    repay(r = (_, u) => u.setTokens(Token(junk, 1L)), funds = junkFunds(payer)))
  private val noSigUsd: W => UTXO = w => fiBox(w, paid = 1L, tokens = Seq(Token(bondAsset, 2L), Token(collateralToken, 100L)))
  rule("rule, repay: a return box takes no SigUSD entry the collateral did not have", Seq(TokenBond), payer, noSigUsd,
    "returnBox.tokens.size <= collateral.size &&" -> "true &&")(repay())(repay(r = (_, u) => u.setTokens(u.tokens :+ Token(SigUSD, 1L): _*)))
  rule("rule, repay: every other collateral token returns whole", Seq(TokenBond), third, onePaid, "otherReturned == otherCollateral &&" -> "true &&")(
    repay(by = third))(repay(r = (_, u) => u.setTokens(u.tokens.map(t => if (t.id == collateralToken) Token(t.id, t.amount - 1L) else t): _*), by = third))
  rule("rule, repay: collateral in the repayment token returns whole when a third party repays", Seq(TokenBond), third, onePaid,
    "returnedRepayment >= heldRepayment - fromCollateral &&" -> "true &&")(repay(by = third))(repay(r = (w, u) => less(w, u, 1L), by = third))
  rule("rule, repay: the collateral nanoERG returns whole when a third party repays", kinds, third, onePaid, " &&\n                            returnBox.value >= ergReturned" -> "")(
    repay(by = third))(repay(r = (_, u) => u.subValue(1L), by = third))
  rule("rule, repay: only the borrower keeps back collateral", kinds, third, onePaid, "if (borrowerAuth) repayment else 0L" -> "repayment")(
    repay(by = third))(repay(r = (w, u) => less(w, u, 1L), by = third))
  /** What the bond with coupon 0 paid owes at `calm`: the repayment and the accrued interest, in its asset. */
  private def owes(w: W): Long = owedAt(at(w), calm(w))
  rule("rule, repay: the borrower keeps back no more than the repayment", Seq(TokenBond), payer, onePaid,
    "returnedRepayment >= heldRepayment - fromCollateral &&" -> "true &&")(repay(r = (w, u) => less(w, u, owes(w))))(
    repay(r = (w, u) => less(w, u, owes(w) + 1L)))
  needed("rule, repay: the borrower may repay out of the collateral", kinds, payer, onePaid, "if (borrowerAuth) repayment else 0L" -> "0L")(
    repay(r = (w, u) => less(w, u, 800L)))
  rule("rule, repay: a token bond's nanoERG is never kept back", Seq(TokenBond), payer, onePaid,
    "if (repaysERG) SELF.value - fee - fromCollateral else SELF.value - fee" -> "SELF.value - fee - fromCollateral")(repay())(
    repay(r = (_, u) => u.subValue(1L)))

  // ═══ ONE RULE AT A TIME: THE LIQUIDATION EXPRESSION ═══════════════════════
  // The bond, its pot and the vault are the real ones; R8 names the expression under test.

  private type Expr = (W, InputUTXO, Contract) => Tx

  private def exprRule(title: String, ks: Seq[Kind], box: (W, Contract) => UTXO, edits: (String, String)*)(good: Expr)(bad: Expr): Unit =
    for (kind <- ks) property(s"$title ($kind)") {
      withCtx { ctx =>
        val w = sigCollateral(ctx, kind)
        val real = fi(ctx).payout
        lazy val without = FiStandardSpecBase.payoutVariant(ctx, edits: _*)
        no(executor(ctx), bad(w, fiIn(w, box(w, real)), real))
        ok(executor(ctx), good(w, fiIn(w, box(w, real)), real))
        ok(executor(ctx), bad(w, fiIn(w, box(w, without)), without))
      }
    }
  private def exprNeeded(title: String, ks: Seq[Kind], box: (W, Contract) => UTXO, edits: (String, String)*)(good: Expr): Unit =
    for (kind <- ks) property(s"$title ($kind)") {
      withCtx { ctx =>
        val w = sigCollateral(ctx, kind)
        val real = fi(ctx).payout
        lazy val without = FiStandardSpecBase.payoutVariant(ctx, edits: _*)
        ok(executor(ctx), good(w, fiIn(w, box(w, real)), real))
        no(executor(ctx), good(w, fiIn(w, box(w, without)), without))
      }
    }
  private val paidOne: (W, Contract) => UTXO = (w, e) => fiBox(w, paid = 1L, liq = e)
  private val paidNone: (W, Contract) => UTXO = (w, e) => fiBox(w, liq = e)
  private def pays(s: (W, UTXO) => UTXO = (_, u) => u, h: W => Int = missed, ins: W => Seq[InputUTXO] = _ => Nil): Expr = (w, b, e) =>
    fiLiquidateTx(w, b, h(w), out = s(w, onTop(proceeds(w, b), standingPot(w, b).toSeq)), ran = e, extraIns = ins(w))

  exprRule("rule, expression: the pot's nanoERG goes on top", kinds, paidOne, "SELF.value - lender(0) + potErg" -> "SELF.value - lender(0)")(
    pays())(pays((_, u) => u.subValue(1L)))
  exprRule("rule, expression: the settlement holds the bond's nanoERG less the fee reserve", kinds, paidNone,
    "settlement.value >= SELF.value - lender(0) + potErg &&" -> "true &&")(pays())(pays((_, u) => u.subValue(1L)))
  exprRule("rule, expression: the pot's coupon tokens go on top of the collateral's", Seq(TokenBond), paidOne,
    "if (potTok == 0L) SELF.tokens" -> "if (potTok >= 0L) SELF.tokens")(pays())(pays((w, u) => less(w, u, w.coupon)))
  exprRule("rule, expression: no token but the bond's and the pot's", kinds, paidOne, " &&\n            settlement.tokens == expected" -> "")(
    pays(ins = w => Seq(withJunk(w, missed(w) - 5, executor(w.ctx)))))(pays((_, u) => plusJunk(u), ins = w => Seq(withJunk(w, missed(w) - 5, executor(w.ctx)))))
  exprNeeded("rule, expression: with no coupon token in the pot the list stays the bond's", Seq(TokenBond),
    (w, e) => fiBox(w, paid = 1L, liq = e, tokens = Seq(Token(bondAsset, 2L), Token(collateralToken, 100L))),
    "if (potTok == 0L) SELF.tokens\n            else if (first < 0)" -> "if (first < 0)")((w, b, e) => {
    val empty = potIn(w, potBox(w, coupons = 0L, claimed = 1L), w.start)
    fiLiquidateTx(w, b, missed(w), ran = e, pots = Seq(empty))
  })
  exprNeeded("rule, expression: collateral without the coupon token takes the coupons on as a last entry", Seq(TokenBond),
    (w, e) => fiBox(w, paid = 1L, liq = e, tokens = Seq(Token(bondAsset, 2L), Token(collateralToken, 100L))),
    "else if (first < 0) SELF.tokens.append(Coll((coin, potTok)))\n            else SELF" -> "else SELF")(pays())
  exprNeeded("rule, expression: before the first coupon it looks for no pot", kinds, paidNone, "lender(3) >= 1L && b.tokens.size > 0" -> "b.tokens.size > 0")(
    pays(h = w => w.due(0) + grace))
  exprNeeded("rule, expression: inputs holding no token are passed over", kinds, paidOne, "b.tokens.size > 0 && b.tokens(0)._1 == nft" -> "b.tokens(0)._1 == nft")(
    pays(ins = w => Seq(wallet(w.ctx, executor(w.ctx), 12, missed(w) - 5))))
  exprNeeded("rule, expression: only the input holding the pot's NFT is counted", kinds, paidOne, "b.tokens.size > 0 && b.tokens(0)._1 == nft" -> "b.tokens.size > 0")(pays())
  exprRule("rule, expression: a bond whose R7 names two tokens has no payout", kinds, paidNoneWith(2), "|| principal.size > 1" -> "")(
    (w, b, e) => pays()(w, b.toUTXO.withRegNum(7, Protocol.tokensValue(loanTokens(w))).toInput(w.ctx, ErgoId.create("dd" * 32), 0.toShort), e))(pays())

  private def paidNoneWith(n: Int): (W, Contract) => UTXO = (w, e) =>
    fiBox(w, liq = e).withRegNum(7, Protocol.tokensValue(Seq(Token(SigUSD, 600L), Token(junk, 1L)).take(n)))

  /** The expression alone, at a script that runs it: the bond refuses these registers before the expression is asked. */
  private def hosted(title: String, edit: (String, String))(good: Seq[Long] => Seq[Long], goodErg: Long)(bad: Seq[Long] => Seq[Long], badErg: Long): Unit =
    property(title) {
      withCtx { ctx =>
        val w = world(ctx)
        val h = missed(w)
        def tx(e: Contract, state: Seq[Long] => Seq[Long], erg: Long): Tx = {
          val box = vars(fiIn(w, fiBox(w, r9 = state(fiState(w)), nft = bondAsset).setContract(FiStandardSpecBase.expressionHost(ctx))),
            Seq(0 -> liqVar(e), 1 -> int(0)))
          txAt(ctx, h, Seq(box, wallet(ctx, executor(ctx), 7, h)), Seq(settled(w, box, box.value + erg, box.tokens, 1.toByte)), executor(ctx).getAddress)
        }
        no(executor(ctx), tx(fi(ctx).payout, bad, badErg))
        ok(executor(ctx), tx(fi(ctx).payout, good, goodErg))
        ok(executor(ctx), tx(FiStandardSpecBase.payoutVariant(ctx, edit), bad, badErg))
      }
    }
  hosted("rule, expression: R9 has exactly 7 Longs", "lender.size != 7 || index" -> "index")(identity, 0L)(_ :+ 0L, 0L)
  hosted("rule, expression: the fee reserve is not negative", "lender(0) >= 0L && lender(0) <= SELF.value" -> "lender(0) <= SELF.value")(
    _.updated(0, 0L), 1L)(_.updated(0, -1L), 1L)
  hosted("rule, expression: the fee reserve is no more than the bond's nanoERG", "lender(0) >= 0L && lender(0) <= SELF.value" -> "lender(0) >= 0L")(
    _.updated(0, 7100000000L), 0L)(_.updated(0, 7100000001L), 0L)

  property("settle: an output index past the outputs or below 0 settles nothing, on either path, and neither does one box named for both") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val b = at(w)
        ok(borrower(ctx), fiRepayTx(w, b, calm(w), vs = Seq(1 -> int(0), 2 -> int(1))))
        Seq(0 -> 9, 0 -> -1, 9 -> 1, -1 -> 1, 0 -> 0, 1 -> 1).foreach { case (s, r) =>
          withClue(s"settlement $s, return $r: ")(no(borrower(ctx), fiRepayTx(w, b, calm(w), vs = Seq(1 -> int(s), 2 -> int(r)))))
        }
        Seq(9, -1, 1).foreach(s => no(executor(ctx), fiLiquidateTx(w, b, missed(w), vs = Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(s)))))
      }
    }
  }
}
