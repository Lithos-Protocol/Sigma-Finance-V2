package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket, SalePricing}
import org.scalatest.propspec.AnyPropSpec

import scala.util.Random

/**
 * ZC_Standard_BondVault while it sells, and ZC_Standard_VaultSale, which prices the sale. Vaults are made by hand here;
 * ZcStandardLiquidationSpec takes bonds into them through their real rules.
 */
class ZcStandardVaultSaleSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

  private def erg(s: String): Long = (BigDecimal(s) * BigDecimal(1000000000L)).toLongExact
  private val T = 200000
  private val nft = Token(secondCollateral, 1L)
  private val lit = StdMarket.Lit.token
  private val sigRsv = StdMarket.SigRsv.token

  /** An ERG loan of 7 ERG backed by 100 units of a token and an ERG a buyer never gets, and the same in other markets. */
  private def usual(ctx: BlockchainContext, currency: Option[ErgoId], start: Long = 30000L, repayment: Long = -1L): OnSaleVault = {
    val r = if (repayment >= 0) repayment else if (currency.isEmpty || currency == lit) erg("7") else 700L
    if (currency.isEmpty) OnSaleVault(ctx, None, r, start, nano = erg("1"), tokens = Seq(Token(collateralToken, 100000L)))
    else OnSaleVault(ctx, currency, r, start, nano = erg("20"), tokens = Seq(Token(collateralToken, 100000L)))
  }
  private val currencies = Seq[Option[ErgoId]](None, Some(SigUSD), sigRsv, lit)

  // ═══ THE PRICE ════════════════════════════════════════════════════════════

  property("price: halves every 60 blocks in a straight line inside each, down to 110%, in every kind of currency") {
    withCtx { ctx =>
      // The first block at which each start price is at 110%, worked out by hand.
      val reached = Seq(15600L -> 36, 18000L -> 47, 24000L -> 70, 30000L -> 92, 60000L -> 152)
      for (currency <- currencies; (start, end) <- reached) withClue(s"$currency at $start: ") {
        val v = usual(ctx, currency, start)
        for (t <- Seq(0, 1, 59, 60, 61, 119, 120, 121, end - 1, end, end + 1, 400, 100000)) withClue(s"$t blocks: ") {
          val whole = v.price(T + t)
          (whole == BigInt(v.debt)) shouldBe t >= end
          val cost = (whole - v.c).toLong
          val over = v.c + cost - v.debt
          val back = if (over > 0) Some(v.back(T + t, 0L)) else None
          v.ok(T + t, 0L, v.sold(T + t), back)
          v.no(T + t, 0L, v.sold(T + t, v.debt - 1L), back)
          if (over > 0) v.no(T + t, 0L, v.sold(T + t), Some(v.back(T + t, 0L, over - 1L)))
          // The holder collects from exactly the block where the price is the debt.
          if (t >= end) accepts(lender(ctx), v.collect(T + t)) else rejectsAtSigning(lender(ctx), v.collect(T + t))
        }
      }
      // 7 ERG repaid from 300%, in numbers: 21, 10.675, 10.5, 10.4125, 7.7875 and 7.7 ERG for the whole lot.
      val v = usual(ctx, None)
      Seq(0 -> "21", 59 -> "10.675", 60 -> "10.5", 61 -> "10.4125", 91 -> "7.7875", 92 -> "7.7", 93 -> "7.7")
        .foreach { case (t, p) => v.price(T + t) shouldBe BigInt(erg(p)) }
    }
  }

  property("price: a purchase priced at one height holds later, and never earlier") {
    withCtx { ctx =>
      val v = usual(ctx, Some(SigUSD))
      Seq(40 -> true, 41 -> true, 90 -> true, 39 -> false, 0 -> false).foreach { case (t, good) =>
        val left = Whole * 7 / 10
        val n = v.next(T + t, left, v.cost(T + 40, left))
        if (good) v.ok(T + t, left, n) else v.no(T + t, left, n)
      }
    }
  }

  // ═══ PARTS ════════════════════════════════════════════════════════════════

  property("parts: the plan's ERG loan, bought at once and by three buyers, leaves the lender 1,100 ERG and the borrower the rest") {
    withCtx { ctx =>
      // 1,000 ERG repaid, 229 SigUSD of collateral. An ERG loan's vault always holds some ERG of its own: 0.001 here.
      val v = OnSaleVault(ctx, None, erg("1000"), nano = minBox, tokens = Seq(Token(SigUSD, 22900L)))
      v.price(T + 66) shouldBe BigInt(erg("1425"))
      // 77.2% raises 1,100.1 ERG: 5,222 cents stay, 22,900 * 0.228 = 5,221.2 rounded up.
      val left = 228000000L
      val back = v.back(T + 66, left)
      back.tokens shouldBe Seq(Token(SigUSD, 5222L))
      v.ok(T + 66, left, v.sold(T + 66), Some(back))
      v.no(T + 66, left, v.sold(T + 66), Some(back.setTokens(Token(SigUSD, 5221L))))
      v.no(T + 66, left, v.sold(T + 66), None)

      // 300 ERG at block 60, 500 at 64 and the rest at 66, each a share at its own block's price.
      def share(w: OnSaleVault, at: Int, pay: Long): Long = w.left - (BigInt(pay) * Whole / (w.price(at) - w.c)).toLong
      val a = share(v, T + 60, erg("300"))
      val one = v.then(v.ok(T + 60, a, v.next(T + 60, a, erg("300"))), a)
      val b = share(one, T + 64, erg("500"))
      val two = one.then(one.ok(T + 64, b, one.next(T + 64, b, erg("500"))), b)
      two.held shouldBe erg("800.001")
      val c = share(two, T + 66, two.debt - two.held)
      val done = two.ok(T + 66, c, two.sold(T + 66), Some(two.back(T + 66, c)))
      done.getOutputsToSpend.get(0).getValue.longValue shouldBe erg("1100")
      done.getOutputsToSpend.get(1).getTokens.get(0).getValue.longValue should (be >= 5100L and be <= 5700L)
      // The lender now collects a plain vault, with no rule.
      val plain = InputUTXO(done.getOutputsToSpend.get(0))
      accepts(lender(ctx), v.collect(T + 67, ruled = false, in = plain))
    }
  }

  property("parts: each buyer pays the share of the price and takes no unit too many, in every currency") {
    withCtx { ctx =>
      for (currency <- currencies) withClue(s"$currency: ") {
        val v = usual(ctx, currency)
        val at = T + 30
        val left = 777777777L
        val next = v.next(at, left)
        v.ok(at, left, next)
        // One raw unit less money, or one more of anything taken.
        v.no(at, left, v.next(at, left, v.cost(at, left) - 1L))
        v.no(at, left, next.setTokens(next.tokens.map(t => if (t.id == collateralToken) t - 1L else t): _*))
        if (!v.erg) v.no(at, left, next.subValue(1L))
        // A smaller share claimed than taken, and a count that does not match.
        v.no(at, left, next.withRegNum(7, v.regs(left + 1L)(3)))
        v.no(at, left + 1L, next)
        v.no(at, left - 1L, next)
        // The next buyer starts from what is left, at the same price for the whole.
        val w = v.then(v.ok(at, left, next), left)
        w.price(at) shouldBe v.price(at)
        w.ok(at, left - Whole / 10, w.next(at, left - Whole / 10))
        w.no(at, left - Whole / 10, w.next(at, left - Whole / 10, w.cost(at, left - Whole / 10) - 1L))
      }
    }
  }

  property("parts: once the price is at the debt, a part still costs its share of the debt, however long ago that was") {
    withCtx { ctx =>
      for (currency <- currencies; t <- Seq(92, 181, 400, 100000)) withClue(s"$currency after $t: ") {
        val v = usual(ctx, currency)
        val left = Whole * 3 / 4
        BigInt(v.cost(T + t, left)) should be >= (BigInt(v.debt - v.c) + 3) / 4
        v.ok(T + t, left, v.next(T + t, left))
        v.no(T + t, left, v.next(T + t, left, v.cost(T + t, left) - 1L))
        v.no(T + t, left, v.next(T + t, left, 0L))
      }
    }
  }

  property("lot: a token cannot be swapped for as much of another, in the vault or in the borrower's part") {
    withCtx { ctx =>
      for (currency <- Seq[Option[ErgoId]](None, Some(SigUSD))) withClue(s"$currency: ") {
        val v = usual(ctx, currency)
        val worthless = Seq(Token(stableToken, 1000000L))
        def swapped(u: UTXO): UTXO = u.setTokens(u.tokens.map(t => if (t.id == collateralToken) Token(stableToken, t.amount) else t): _*)
        def tried(at: Int, after: Long, next: UTXO, back: Option[UTXO] = None) = v.tx(at, after, next, back, more = worthless)
        val (at, left) = (T + 30, Whole * 6 / 10)
        accepts(executor(ctx), tried(at, left, v.next(at, left)))
        rejectsAtSigning(executor(ctx), tried(at, left, swapped(v.next(at, left))))
        val back = v.back(at, Whole / 10)
        accepts(executor(ctx), tried(at, Whole / 10, v.sold(at), Some(back)))
        rejectsAtSigning(executor(ctx), tried(at, Whole / 10, v.sold(at), Some(swapped(back))))
      }
    }
  }

  property("parts: at least 0.01% at a time, unless it ends the sale") {
    withCtx { ctx =>
      for (currency <- currencies) withClue(s"$currency: ") {
        val v = usual(ctx, currency)
        val at = T + 50
        v.ok(at, Whole - 100000L, v.next(at, Whole - 100000L))
        v.no(at, Whole - 99999L, v.next(at, Whole - 99999L))
        v.no(at, Whole, v.next(at, Whole))
        // Money for no share moves nothing, however much, until it ends the sale.
        v.no(at, Whole, v.next(at, Whole, v.debt - v.held - 1L))
        // More left than before: a buyer would be paid.
        rejectsAtSigning(executor(ctx), v.tx(at, Whole + 10000000L, v.next(at, Whole + 10000000L, 0L), more = Seq(Token(collateralToken, 1000L))))
        // A last sliver of 0.005% may go, since nothing is left after it.
        val sliver = v.copy(left = 50000L, raised = v.debt - v.c - 1L)
        sliver.ok(T + 400, 0L, sliver.sold(T + 400), Some(sliver.back(T + 400, 0L)))
      }
    }
  }

  property("parts: any split of a purchase at one height costs at least as much as the sum bought at once") {
    withCtx { ctx =>
      val random = new Random(20261230L)
      for (i <- 1 to 16; currency <- currencies) {
        val repayment = if (currency.isEmpty || currency == lit) erg("0.5") + (random.nextDouble() * 9e9).toLong else 1L + random.nextInt(2000)
        val nano = if (currency.isEmpty) 1L * minBox + random.nextInt(1000000) else (random.nextDouble() * 2e10).toLong
        val v0 = OnSaleVault(ctx, currency, repayment, 15000L + random.nextInt(45001), nano, own = 0L,
          tokens = Seq(Token(collateralToken, 1L + random.nextInt(5000)), Token(stableToken, 1L + random.nextInt(3))))
        val at = T + random.nextInt(170)
        withClue(s"case $i, $currency, $repayment from ${v0.start} at $at: ") {
          var v = v0
          var sold = 0L
          var steps = 0
          while (steps < 3 && v.held + v.cost(at, v.left - Whole / 5) < v.debt) {
            val after = v.left - 10000000L - (random.nextDouble() * (Whole / 5 - 10000000L)).toLong
            v = v.then(v.ok(at, after, v.next(at, after)), after)
            sold = Whole - after
            steps += 1
            BigInt(v.raised) should be >= SalePricing.cost(v0.price(at), v0.c, sold)
            v.tokens.zip(v0.tokens).foreach { case (now, was) => BigInt(now.amount) * Whole should be >= BigInt(was.amount) * after }
          }
          // Whoever takes the rest leaves the lender whole.
          val over = v.held + v.cost(at, 0L) - v.debt
          over should be >= 0L
          v.ok(at, 0L, if (v.erg && over < minBox) v.sold(at, v.debt + over) else v.sold(at),
            if (over >= (if (v.erg) minBox else 1L)) Some(v.back(at, 0L)) else None)
        }
      }
    }
  }

  // ═══ ENDING THE SALE ══════════════════════════════════════════════════════

  property("end: the purchase that reaches the debt must end the sale, and what is over goes to the borrower") {
    withCtx { ctx =>
      for (currency <- currencies) withClue(s"$currency: ") {
        val v = usual(ctx, currency)
        val at = T + 60 // 150%: 7.7 of 10.5
        val enough = Whole - (BigInt(v.debt - v.c) * Whole / (v.price(at) - v.c)).toLong - 1L
        v.held + v.cost(at, enough) should be >= v.debt
        val back = v.back(at, enough)
        v.ok(at, enough, v.sold(at), Some(back))
        // It cannot go on selling with the debt in it, nor stop short of it.
        v.no(at, enough, v.next(at, enough))
        v.no(at, enough, v.sold(at, v.debt - 1L), Some(back))
        // The borrower's part: their script, this vault's tag, everything that stays.
        v.no(at, enough, v.sold(at), None)
        v.no(at, enough, v.sold(at), Some(back.setContract(otherTree(ctx))))
        v.no(at, enough, v.sold(at), Some(back.withRegNum(4, bytesValue(v.bondId.getBytes))))
        v.no(at, enough, v.sold(at), Some(back.setTokens(back.tokens.map(t => if (t.id == collateralToken) t - 1L else t): _*)))
        v.no(at, enough, v.sold(at), Some(back.setTokens(back.tokens.filterNot(_.id == collateralToken): _*)))
        if (!v.erg) v.no(at, enough, v.sold(at), Some(back.subValue(1L)))
        // The vault ends plain: the currency alone, no register left behind it, and fresh.
        val end = v.sold(at)
        v.no(at, enough, end.setTokens(end.tokens :+ Token(collateralToken, 1L): _*), Some(back))
        v.no(at, enough, end.setRegs(v.regs(enough): _*), Some(back))
        v.no(at, enough, end.setRegs(v.regs(enough).take(3): _*), Some(back))
        if (!v.erg) v.no(at, enough, end.setValue(minBox - 1L), Some(back))
        // Taking everything costs the whole price, and the borrower gets the difference in the loan's currency.
        val all = v.back(at, 0L)
        v.ok(at, 0L, v.sold(at), Some(all))
        v.no(at, 0L, v.sold(at), None)
        v.no(at, 0L, v.sold(at, v.debt + 1L), Some(v.back(at, 0L, v.held + v.cost(at, 0L) - v.debt - 1L)))
      }
    }
  }

  property("end: a borrower buys everything back for the debt at any height, without bringing the price") {
    withCtx { ctx =>
      for (currency <- currencies; t <- Seq(0, 59, 92, 5000)) withClue(s"$currency after $t: ") {
        val v = usual(ctx, currency, 60000L)
        // No share taken: they add what is missing, and all of the lot comes back to them.
        val back = v.back(T + t, Whole, 0L)
        val tx = accepts(borrower(ctx), v.tx(T + t, Whole, v.sold(T + t), Some(back), by = borrower(ctx)))
        tx.getOutputsToSpend.get(1).getTokens.get(0).getValue.longValue shouldBe 100000L
        rejectsAtSigning(borrower(ctx), v.tx(T + t, Whole, v.sold(T + t, v.debt - 1L), Some(back), by = borrower(ctx)))
        // Someone else who pays it may not keep the lot.
        v.no(T + t, Whole, v.sold(T + t), None)
      }
    }
  }

  property("end: under 0.001 ERG for the borrower and no token needs no output, and stays in the vault") {
    withCtx { ctx =>
      // ERG loan, everything bought one block before 110%: 7.7875 against 7.7. A smaller loan leaves dust.
      val small = OnSaleVault(ctx, None, erg("0.05"), nano = minBox, tokens = Seq(nft))
      val at = T + 91
      val over = small.price(at).toLong - small.debt
      over should (be > 0L and be < minBox)
      small.ok(at, 0L, small.sold(at, small.debt + over), None)
      small.no(at, 0L, small.sold(at, small.debt + over - 1L), None)
      // At 0.001 ERG the borrower has an output.
      val more = OnSaleVault(ctx, None, erg("0.08"), nano = minBox, tokens = Seq(nft))
      val gives = more.price(at).toLong - more.debt
      gives shouldBe minBox
      more.no(at, 0L, more.sold(at, more.debt + gives), None)
      more.ok(at, 0L, more.sold(at), Some(more.back(at, 0L)))
      // SigUSD loan backed by ERG alone: what stays of the ERG is dust or it is not.
      for ((nano, needs) <- Seq(minBox - 1L -> false, minBox -> true)) {
        val v = OnSaleVault(ctx, Some(SigUSD), 700L, nano = nano)
        // Paid in full, nothing taken: all of the ERG stays.
        if (needs) v.no(T, Whole, v.sold(T).addValue(nano), None) else v.ok(T, Whole, v.sold(T).addValue(nano), None)
        v.no(T, Whole, v.sold(T).addValue(nano - 1L), None)
      }
      // One raw unit of the loan's token is never dust.
      val cent = OnSaleVault(ctx, Some(SigUSD), 700L, start = 30000L, nano = 0L, tokens = Seq(nft))
      val c = T + 91
      cent.no(c, 0L, cent.sold(c, cent.price(c).toLong), None)
      cent.ok(c, 0L, cent.sold(c), Some(cent.back(c, 0L)))
    }
  }

  // ═══ WHAT IS IN A LOT ═════════════════════════════════════════════════════

  property("lot: ERG is shared out, a thin token rounds for the vault, and an NFT leaves only with everything left") {
    withCtx { ctx =>
      // A SigUSD loan backed by 100 ERG, 5 units of a thin token and an NFT. Someone buys 30%.
      val v = OnSaleVault(ctx, Some(SigUSD), 70000L, nano = erg("100"), tokens = Seq(Token(collateralToken, 5L), nft))
      val (at, left) = (T + 20, Whole * 7 / 10)
      val next = v.next(at, left)
      next.value shouldBe erg("70") + minBox
      next.tokens.slice(1, 3) shouldBe Seq(Token(collateralToken, 4L), nft)
      val sold = v.ok(at, left, next)
      v.no(at, left, next.setTokens(next.tokens.map(t => if (t.id == collateralToken) t - 1L else t): _*))
      v.no(at, left, next.setTokens(next.tokens.filterNot(_.id == secondCollateral): _*))
      // A buyer may leave things behind.
      v.ok(at, left, next.setTokens(next.tokens.map(t => if (t.id == collateralToken) Token(collateralToken, 5L) else t): _*).addValue(erg("5")))
      // Everything that is left, NFT included, at the full price of what is left.
      val w = v.then(sold, left)
      val end = T + 25
      w.ok(end, 0L, w.sold(end), Some(w.back(end, 0L)))
      w.cost(end, 0L) shouldBe SalePricing.ceil((w.price(end)) * 7, 10).toLong
      // With one billionth left the NFT stays, and goes to the borrower if that ends the sale.
      val back = w.back(end, 1L)
      back.tokens.take(2) shouldBe Seq(Token(collateralToken, 1L), nft)
      w.ok(end, 1L, w.sold(end), Some(back))
      w.no(end, 1L, w.sold(end), Some(back.setTokens(back.tokens.filterNot(_.id == secondCollateral): _*)))
    }
  }

  property("lot: the loan's own currency is not for sale and comes off the price, wherever it stands among the tokens") {
    withCtx { ctx =>
      // $7 repaid, $4 of it already there. At 150% the rest costs $6.50, and half of it $3.25.
      val v = OnSaleVault(ctx, Some(SigUSD), 700L, nano = erg("10"), own = 400L, tokens = Seq(Token(collateralToken, 1000L), Token(stableToken, 9L)))
      val at = T + 60
      v.cost(at, 0L) shouldBe 650L
      v.cost(at, Whole / 2) shouldBe 325L
      val next = v.next(at, Whole / 2)
      next.tokens(3) shouldBe Token(SigUSD, 725L)
      v.ok(at, Whole / 2, next)
      // The entry may stand anywhere, but once, and the lot's own order stays.
      val Seq(r, a, b, usd) = next.tokens
      v.ok(at, Whole / 2, next.setTokens(r, usd, a, b))
      v.no(at, Whole / 2, next.setTokens(r, usd, b, a))
      v.no(at, Whole / 2, next.setTokens(a, r, b, usd))
      v.no(at, Whole / 2, next.setTokens(r, a, b))
      // An ERG loan's own ERG works the same: 2 of 7 ERG there, 8.5 for the rest at 150%.
      val e = OnSaleVault(ctx, None, erg("7"), nano = erg("2"), tokens = Seq(Token(collateralToken, 1000L)))
      e.cost(at, 0L) shouldBe erg("8.5")
      e.ok(at, 0L, e.sold(at), Some(e.back(at, 0L)))
      e.ok(at, Whole * 3 / 4, e.next(at, Whole * 3 / 4))
      e.no(at, Whole * 3 / 4, e.next(at, Whole * 3 / 4).subValue(1L))
    }
  }

  property("lot: nothing may join a vault, and a currency split over entries is refused") {
    withCtx { ctx =>
      val v = usual(ctx, Some(SigUSD))
      val (at, left) = (T + 30, Whole * 6 / 10)
      val next = v.next(at, left)
      def judged(n: UTXO): Boolean = scriptAllows(v.tx(at, left, n, more = Seq(nft)), 0)
      judged(next) shouldBe true
      judged(next.setTokens(next.tokens :+ nft: _*)) shouldBe false
      // The SDK refuses a box that lists one token twice, so the script is run alone.
      val usd = next.tokens.last
      judged(next.setTokens(next.tokens.init ++ Seq(Token(SigUSD, 1L), Token(SigUSD, usd.amount - 1L)): _*)) shouldBe false
      val end = T + 400
      val sold = v.sold(end)
      def ended(n: UTXO): Boolean = scriptAllows(v.tx(end, 0L, n), 0)
      ended(sold) shouldBe true
      ended(sold.setTokens(sold.tokens.head, Token(SigUSD, 1L), Token(SigUSD, v.debt - 1L))) shouldBe false
    }
  }

  // ═══ THE VAULT'S OWN CHECKS ═══════════════════════════════════════════════

  property("vault: a purchase keeps the script, the bond's tag, the path, the rule, the terms and the two units, with a fresh stamp") {
    withCtx { ctx =>
      for (currency <- Seq[Option[ErgoId]](None, Some(SigUSD))) withClue(s"$currency: ") {
        val v = usual(ctx, currency)
        val (at, left) = (T + 30, Whole * 6 / 10)
        val next = v.next(at, left)
        v.ok(at, left, next.setCreationHeight(at - 15))
        v.no(at, left, next.setCreationHeight(at - 16))
        v.no(at, left, next.setContract(otherTree(ctx)))
        v.no(at, left, next.withRegNum(4, bytesValue(v.in.id.getBytes)))
        v.no(at, left, next.withRegNum(5, ErgoValue.of(0.toByte)))
        v.no(at, left, next.withRegNum(6, bytesValue(alwaysTrue(ctx).hashedValueBytes)))
        val terms = Seq(v.repayment, v.start, v.began.toLong, left, v.c)
        for (i <- terms.indices) v.no(at, left, next.withRegNum(7, longsValue(terms.updated(i, terms(i) - 1L): _*)))
        v.no(at, left, next.withRegNum(7, longsValue(terms :+ 0L: _*)))
        v.no(at, left, next.withRegNum(8, bytesValue(hashOf(otherTree(ctx)) ++ currency.fold(Array.emptyByteArray)(_.getBytes))))
        v.no(at, left, next.setRegs(next.registers.take(4): _*))
        // The sale's end is held to the same: tag, path and stamp.
        val (end, sold) = (T + 400, v.sold(T + 400))
        v.ok(end, 0L, sold.setCreationHeight(end - 15))
        v.no(end, 0L, sold.setCreationHeight(end - 16))
        v.no(end, 0L, sold.withRegNum(4, bytesValue(v.in.id.getBytes)))
        v.no(end, 0L, sold.withRegNum(5, ErgoValue.of(0.toByte)))
        v.no(end, 0L, sold.setContract(otherTree(ctx)))
        // The units: neither burned, nor sold as part of the lot.
        rejectsAtSigning(executor(ctx), buildAt(ctx, at, Seq(v.buying(left), v.wallet()), Seq(next.setTokens(Token(v.asset, 1L) +: next.tokens.tail: _*)),
          executor(ctx).getAddress))
      }
    }
  }

  property("vault: only the rule R6 names prices a purchase or lets the holder in") {
    withCtx { ctx =>
      val v = usual(ctx, Some(SigUSD))
      val (at, left) = (T + 30, Whole * 6 / 10)
      def tx(rule: Contract): UnsignedTransaction = buildAt(ctx, at, Seq(v.in.withCtxVar(0.toByte, ErgoValue.of(0))
        .withCtxVar(3.toByte, ErgoValue.of(left)).withCtxVar(8.toByte, liqVar(rule)), v.wallet()), Seq(v.next(at, left)), executor(ctx).getAddress)
      accepts(executor(ctx), tx(saleRule(ctx)))
      rejectsAtSigning(executor(ctx), tx(alwaysTrue(ctx)))
      rejectsAtSigning(executor(ctx), buildAt(ctx, at, Seq(v.in.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(left)),
        v.wallet()), Seq(v.next(at, left)), executor(ctx).getAddress))
      // A vault that names a rule which allows everything still keeps the units, the tag and the path.
      val free = v.box.withRegNum(6, bytesValue(alwaysTrue(ctx).hashedValueBytes))
      val in = inputAt(free, ctx, 0)
      def loose(n: UTXO): UnsignedTransaction = buildAt(ctx, at, Seq(in.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(8.toByte, liqVar(alwaysTrue(ctx))),
        v.wallet()), Seq(n), executor(ctx).getAddress)
      val bare = UTXO(free.contract, minBox, Seq(Token(v.asset, 2L)), free.registers.take(2), Some(at))
      accepts(executor(ctx), loose(bare))
      accepts(executor(ctx), loose(bare.setRegs(free.registers.take(3): _*)))
      rejectsAtSigning(executor(ctx), loose(bare.setTokens(Token(v.asset, 1L))))
      rejectsAtSigning(executor(ctx), loose(bare.setContract(otherTree(ctx))))
      rejectsAtSigning(executor(ctx), loose(bare.withRegNum(4, bytesValue(v.in.id.getBytes))))
      rejectsAtSigning(executor(ctx), loose(bare.withRegNum(5, ErgoValue.of(0.toByte))))
      rejectsAtSigning(executor(ctx), loose(bare.setCreationHeight(at - 16)))
      rejectsAtSigning(executor(ctx), loose(bare.setRegs(v.box.registers: _*)))
    }
  }

  property("collect: the holder burns all three units, from 110% on, and takes money and goods together") {
    withCtx { ctx =>
      val v0 = usual(ctx, Some(SigUSD))
      val v = v0.then(v0.ok(T + 80, Whole / 2, v0.next(T + 80, Whole / 2)), Whole / 2)
      rejectsAtSigning(lender(ctx), v.collect(T + 91))
      val got = accepts(lender(ctx), v.collect(T + 92))
      got.getOutputsToSpend.get(0).getTokens.size shouldBe 2
      rejectsAtSigning(lender(ctx), v.collect(T + 92, ruled = false))
      rejectsAtSigning(lender(ctx), v.collect(T + 92, burn = 2L))
      rejectsAtSigning(lender(ctx), v.collect(T + 92, burn = 2L, unit = false))
      // The sale stays open at 110% until then.
      v.ok(T + 5000, 0L, v.sold(T + 5000), Some(v.back(T + 5000, 0L)))
      // The start price may be one the price formula reaches the debt from at once.
      accepts(lender(ctx), usual(ctx, Some(SigUSD), start = 11000L).collect(T))
      rejectsAtSigning(lender(ctx), usual(ctx, Some(SigUSD), start = 11200L).collect(T))
    }
  }

  property("last resort: after 21,600 blocks without a move the holder needs no rule, and not a block before") {
    withCtx { ctx =>
      // A rule that never passes, as a broken one would be.
      val v = usual(ctx, None)
      val stuck = inputAt(v.box.withRegNum(6, bytesValue(neverTrue(ctx).hashedValueBytes)), ctx, 0)
      def late(after: Int, burn: Long = 3L): UnsignedTransaction = v.collect(T + after, ruled = false, burn = burn, in = stuck)
      rejectsAtSigning(lender(ctx), late(21600))
      accepts(lender(ctx), late(21601))
      rejectsAtSigning(lender(ctx), late(21601, burn = 2L))
      // It counts from the vault's stamp, which a purchase renews.
      val moved = v.then(v.ok(T + 50, Whole / 2, v.next(T + 50, Whole / 2)), Whole / 2)
      rejectsAtSigning(lender(ctx), moved.collect(T + 21650, ruled = false))
      accepts(lender(ctx), moved.collect(T + 21651, ruled = false))
      // Buying needs the rule for good.
      val buyer = executor(ctx)
      rejectsAtSigning(buyer, buildAt(ctx, T + 21601, Seq(stuck.withCtxVar(0.toByte, ErgoValue.of(0)), v.wallet()),
        Seq(v.sold(T + 21601).setValue(minBox)), buyer.getAddress))
    }
  }

  property("a repayment is the holder's at once, whatever its sender wrote after R5") {
    withCtx { ctx =>
      // The bond checks R4 and R5 only. A register of another type, or a rule nobody can run, must not hold the money.
      val rule = bytesValue(neverTrue(ctx).hashedValueBytes)
      for (junk <- Seq[Seq[ErgoValue[_]]](Nil, Seq(rule), Seq(ErgoValue.of(7)), Seq(ErgoValue.of(1L), longsValue(1L)), saleRegs(ctx, 700L, 60000L, T, 0L, SigUSD.getBytes))) {
        val f = flow(ctx, TokenBond)
        val fill = filled(f)
        val bond = spendOutput(fill, 1)
        val box = repaidBox(f, bond)
        val paid = accepts(f.owner, standardRepayTx(f, repayInput(bond), settle = box.setRegs(box.registers ++ junk: _*)))
        accepts(f.holder, standardClaimTx(f, spendOutput(paid, 0), spendOutput(fill, 0)))
      }
    }
  }

  property("refresh: a selling vault two years old becomes a plain one, and only then") {
    withCtx { ctx =>
      val v = usual(ctx, None)
      val at = T + 525601
      def tx(next: UTXO, height: Int = at): UnsignedTransaction = buildAt(ctx, height, Seq(v.in.withCtxVar(9.toByte, ErgoValue.of(0)), v.wallet()),
        Seq(next.setCreationHeight(height)), executor(ctx).getAddress)
      val plain = v.box.setRegs(v.box.registers.take(2): _*)
      val renewed = accepts(executor(ctx), tx(plain))
      rejectsAtSigning(executor(ctx), tx(plain, at - 1))
      rejectsAtSigning(executor(ctx), tx(v.box))
      rejectsAtSigning(executor(ctx), tx(plain.setTokens(plain.tokens.init: _*)))
      accepts(lender(ctx), v.collect(at + 1, ruled = false, in = InputUTXO(renewed.getOutputsToSpend.get(0))))
    }
  }

  // ═══ SEVERAL VAULTS, EXTREME AMOUNTS ══════════════════════════════════════

  property("two vaults of one borrower need two successors and two payments") {
    withCtx { ctx =>
      val at = T + 60
      val a = usual(ctx, Some(SigUSD))
      val b = a.copy(asset = ErgoId.create("f22d" * 16), index = 1)
      def both(sold: Seq[Int], back: Seq[Int], outs: Seq[UTXO]): UnsignedTransaction = buildAt(ctx, at, Seq(a, b).zipWithIndex.map { case (v, i) =>
        v.in.withCtxVar(0.toByte, ErgoValue.of(sold(i))).withCtxVar(2.toByte, ErgoValue.of(back(i))).withCtxVar(3.toByte, ErgoValue.of(0L))
          .withCtxVar(8.toByte, liqVar(saleRule(ctx))) } :+ a.wallet(), outs, executor(ctx).getAddress)
      val outs = Seq(a.sold(at), b.sold(at), a.back(at, 0L), b.back(at, 0L))
      accepts(executor(ctx), both(Seq(0, 1), Seq(2, 3), outs))
      rejectsAtSigning(executor(ctx), both(Seq(0, 1), Seq(2, 2), outs))
      rejectsAtSigning(executor(ctx), both(Seq(1, 0), Seq(2, 3), outs))
      rejectsAtSigning(executor(ctx), both(Seq(0, 1), Seq(3, 2), outs))
    }
  }

  property("extremes: one raw unit repaid, and amounts no Long holds") {
    withCtx { ctx =>
      // One cent repaid: two owed, and three asked at first.
      val v = OnSaleVault(ctx, Some(SigUSD), 1L, tokens = Seq(Token(collateralToken, 10L)))
      v.debt shouldBe 2L
      v.price(T) shouldBe BigInt(3)
      v.ok(T, 0L, v.sold(T), Some(v.back(T, 0L)))
      v.no(T, 0L, v.sold(T), None)
      // A tenth still costs a whole cent.
      v.ok(T, Whole * 9 / 10, v.next(T, Whole * 9 / 10))
      v.next(T, Whole * 9 / 10).tokens.last shouldBe Token(SigUSD, 1L)
      v.no(T, Whole * 9 / 10, v.next(T, Whole * 9 / 10, 0L))
      // A repayment past any price: nobody can buy, the holder still collects.
      val huge = usual(ctx, Some(SigUSD), repayment = Long.MaxValue)
      huge.no(T + 91, Whole / 2, huge.box.setTokens(huge.box.tokens :+ Token(SigUSD, Long.MaxValue / 8): _*).withRegNum(7, huge.regs(Whole / 2)(3))
        .setCreationHeight(T + 91))
      accepts(lender(ctx), huge.collect(T + 92))
      rejectsAtSigning(lender(ctx), huge.collect(T + 91))
      // Counts far outside a lot, chosen so that a difference overflows, take nothing.
      for (after <- Seq(-1L, -Whole, Long.MinValue, Long.MaxValue)) withClue(s"$after left: ") {
        val w = usual(ctx, Some(SigUSD))
        w.no(T + 60, after, w.sold(T + 60), Some(tagged(borrowerTree(ctx), minBox, w.in.id, Seq(Token(collateralToken, 1L)))))
      }
    }
  }
}
