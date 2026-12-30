package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

import scala.util.{Random, Try}

/**
 * Audit of the rules for unpaid loans (30 December 2026): the three contracts that sell in parts, against models written from
 * their documentation alone. Each case is a random lot, price, height and count, a purchase that just satisfies the model, and
 * up to two changes to it. The script and the model must agree on every one. No price here comes from `SalePricing`.
 * `AUDIT_FUZZ` sets the cases for each contract and market, 400 by default. The audit ran 20,000.
 */
class SaleFuzzAuditSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, exchange}

  private val cases = sys.env.get("AUDIT_FUZZ").map(_.toInt).getOrElse(400)
  private val W = BigInt(1000000000L)
  private val T0 = 200000
  private val shareId = ErgoId.create("5a" * 32)
  private val ids = Seq(collateralToken, secondCollateral, ErgoId.create("dd" * 32))
  private val worthless = stableToken

  private def up(n: BigInt, d: BigInt): BigInt = { val (q, r) = n /% d; if (r > 0) q + 1 else q }
  /** What `full / d` becomes `t` blocks into a price that halves every `h`: k whole halvings, then a line to the next. */
  private def fallen(full: BigInt, d: BigInt, h: Long, t: Long, cap: Int = 1000): (BigInt, BigInt) = {
    val (k, r) = ((t / h).toInt, t % h)
    // Between k and k+1 halvings the price loses half of itself over h blocks.
    (full * (2 * h - r), d * 2 * h * (BigInt(1) << k.min(cap)))
  }
  private def larger(a: (BigInt, BigInt), b: (BigInt, BigInt)): (BigInt, BigInt) = if (a._1 * b._2 >= b._1 * a._2) a else b

  private def longs(u: UTXO, r: Int): Option[Seq[Long]] = u.registers.lift(r - 4).flatMap(_ => Try(u.parseCollReg[Long](r - 4).toSeq.map(x => x: Long)).toOption)
  private def bytes(u: UTXO, r: Int): Option[Seq[Byte]] = u.registers.lift(r - 4).flatMap(_ => Try(u.parseCollReg[Byte](r - 4).toSeq.map(x => x: Byte)).toOption)
  private def byte(u: UTXO, r: Int): Option[Byte] = u.registers.lift(r - 4).flatMap(v => Try(v.getValue.asInstanceOf[Byte]).toOption)
  private def eight(b: Seq[Byte]): Option[Long] = if (b.size == 8) Some(java.nio.ByteBuffer.wrap(b.toArray).getLong) else None

  /** A lot beside `currency`: how its entries must look once `after` of `before` billionths stay. */
  private def lotKept(lot: Seq[Token], entries: Seq[Token], currency: Option[ErgoId], after: BigInt, before: BigInt): Boolean = {
    val rest = entries.filterNot(t => currency.contains(t.id))
    rest.map(_.id) == lot.map(_.id) && rest.zip(lot).forall { case (r, l) => BigInt(r.amount) * before >= BigInt(l.amount) * after }
  }
  private def cashIn(entries: Seq[Token], currency: Option[ErgoId]): Seq[Long] = entries.filter(t => currency.contains(t.id)).map(_.amount)

  /** What a buyer proposes: the contract's successor, the borrower's output if named, and the count claimed. */
  private case class Offer(next: UTXO, back: Option[UTXO], after: Long, note: List[String] = Nil)

  // ─── the changes tried ────────────────────────────────────────────────────

  private def nudge(r: Random): Long = r.nextInt(6) match { case 0 | 1 => -1L; case 2 => 1L; case 3 => -(1L + r.nextInt(1000)); case 4 => 1L + r.nextInt(1000); case _ => -(1L + r.nextInt(1000000)) }
  private def shifted(t: Token, by: Long): Token = Token(t.id, math.max(1L, t.amount + by))
  private def change(r: Random, u: UTXO, currency: Option[ErgoId]): (UTXO, String) = {
    val i = if (u.tokens.isEmpty) 0 else r.nextInt(u.tokens.size)
    r.nextInt(12) match {
      case 0 | 1 => val by = nudge(r); (u.setValue(math.max(1L, u.value + by)), s"value $by")
      case 2 | 3 | 4 if u.tokens.nonEmpty => val by = nudge(r); (u.setTokens(u.tokens.updated(i, shifted(u.tokens(i), by)): _*), s"token $i $by")
      case 5 if u.tokens.nonEmpty => (u.setTokens(u.tokens.patch(i, Nil, 1): _*), s"token $i gone")
      case 6 if u.tokens.size > 2 => val j = r.nextInt(u.tokens.size); (u.setTokens(u.tokens.updated(i, u.tokens(j)).updated(j, u.tokens(i)): _*), s"tokens $i $j swapped")
      case 7 if u.tokens.nonEmpty && u.tokens(i).amount > 1 => val t = u.tokens(i)
        (u.setTokens((u.tokens.updated(i, Token(t.id, 1L)) :+ Token(t.id, t.amount - 1L)): _*), s"token $i in two entries")
      case 8 if u.tokens.size > 1 => val k = 1 + r.nextInt(u.tokens.size - 1); (u.setTokens(u.tokens.updated(k, Token(worthless, u.tokens(k).amount)): _*), s"token $k replaced")
      case 9 => (u.setTokens(u.tokens :+ Token(worthless, 1L + r.nextInt(5)): _*), "a token added")
      case 10 if u.registers.nonEmpty => val k = r.nextInt(u.registers.size); (u.setRegs(u.registers.take(k): _*), s"registers cut to $k")
      case 11 if u.registers.size > 3 => longs(u, 7).map { t =>
        val k = r.nextInt(t.size); (u.withRegNum(7, longsValue(t.updated(k, t(k) + nudge(r)): _*)), s"R7($k)") }.getOrElse((u, "nothing"))
      case _ => (u, "nothing")
    }
  }

  private def rnd(r: Random, n: Long): Long = (r.nextDouble() * n).toLong
  private def amount(r: Random): Long = r.nextInt(5) match { case 0 => 1L; case 1 => 1L + r.nextInt(5); case 2 => 90L + r.nextInt(20); case 3 => 1L + rnd(r, 1000000L); case _ => 1L + rnd(r, 1L << 60) }
  private def count(r: Random, left: Long): Long = r.nextInt(12) match {
    case 0 | 1 => 0L; case 2 => left - 100000L; case 3 => left - 99999L; case 4 => 1L; case 5 => left; case 6 => left + 1L; case 7 => -1L
    case _ => rnd(r, left)
  }

  /** Runs `script` and `model` on the same proposals and counts what happened. */
  private def compare(ctx: BlockchainContext, name: String)(one: (Random, Int) => (String, UnsignedTransaction, Boolean, Offer)): Unit = {
    val random = new Random(20261230L)
    var (yes, no) = (0, 0)
    val broken = scala.collection.mutable.Map.empty[String, Int].withDefaultValue(0)
    for (i <- 1 to cases) {
      Try(one(random, i)) match {
        case scala.util.Failure(e) => broken(String.valueOf(e.getMessage).replaceAll("\\s+", " ").take(70)) += 1
        case scala.util.Success((what, tx, expected, o)) =>
          val got = scriptAllows(tx, 0)
          if (got != expected) fail(s"$name case $i: the script says $got and the documentation $expected.\n$what\nafter ${o.after}, changes ${o.note.mkString(", ")}\nnext ${o.next}\nback ${o.back}")
          if (got) yes += 1 else no += 1
      }
    }
    info(s"$name: $yes allowed, $no refused, ${broken.values.sum} not buildable: ${broken.toSeq.sortBy(-_._2).take(4).map { case (m, n) => s"$n $m" }.mkString("; ")}")
    yes should be > cases / 25
    no should be > cases / 5
  }

  private def rich(ctx: BlockchainContext): Seq[InputUTXO] = Seq(funding(ctx, executor(ctx), 7, 4000000000000000L,
    Token(SigUSD, Long.MaxValue / 4) +: Token(worthless, Long.MaxValue / 4) +: ids.map(Token(_, Long.MaxValue / 4))))
  private def edited(r: Random, o: Offer, currency: Option[ErgoId]): Offer = (0 until Seq(0, 0, 1, 1, 1, 2)(r.nextInt(6))).foldLeft(o) { (o, _) =>
    r.nextInt(8) match {
      case 0 if o.back.isDefined => o.copy(back = None, note = "no output for the borrower" :: o.note)
      case 1 | 2 | 3 if o.back.isDefined => val (b, n) = change(r, o.back.get, currency); o.copy(back = Some(b), note = s"back: $n" :: o.note)
      case 4 => val by = nudge(r); o.copy(after = o.after + by, note = s"count var $by" :: o.note)
      case 5 => val s = Seq(14, 15, 16)(r.nextInt(3)); o.copy(next = o.next.setCreationHeight(o.next.creationHeight.get - s), note = s"stamped $s back" :: o.note)
      case _ => val (n, w) = change(r, o.next, currency); o.copy(next = n, note = s"next: $w" :: o.note)
    }
  }

  // ═══ THE LOAN'S OWN SALE ══════════════════════════════════════════════════

  private case class Loan(R: Long, start: Long, C: Long, left: Long, held: Long, t: Long, lot: Seq[Token], lotErg: Long, currency: Option[ErgoId]) {
    val D: BigInt = up(BigInt(R) * 110, 100)
    val whole: BigInt = { val (n, d) = fallen(BigInt(R) * start, 10000, 60, t); up(n, d).max(D) }
    def cost(after: BigInt): BigInt = up((whole - C) * (left - after), W)
    def share(n: Long, after: BigInt): BigInt = up(BigInt(n) * after, left)
    val erg: Boolean = currency.isEmpty
  }

  private def loanAllows(l: Loan, self: InputUTXO, o: Offer, at: Int): Boolean = {
    val box = self.toUTXO
    val n = o.next
    val after = BigInt(o.after)
    val sold = BigInt(l.left) - after
    if (!sold.isValidLong) return false
    val stamped = n.creationHeight.exists(_ >= at - 15)
    val vault = n.contract.ergoTreeHex == box.contract.ergoTreeHex && n.tokens.headOption.exists(t => t.id == box.tokens.head.id && t.amount == box.tokens.head.amount) &&
      bytes(n, 4) == bytes(box, 4) && byte(n, 5).contains(1.toByte) && stamped
    if (!vault) return false
    val goods = n.tokens.tail
    val cash = cashIn(goods, l.currency)
    val got: BigInt = if (l.erg) n.value else cash.map(BigInt(_)).sum
    val raised = BigInt(l.held) + l.cost(after)
    val once = cash.size <= 1
    if (n.registers.size > 2) {
      // Still on sale: 0.01% at least, under the debt, the lot's share stays, rule, terms and owner stay.
      bytes(n, 6) == bytes(box, 6) && longs(n, 7).contains(longs(box, 7).get.updated(3, o.after)) && bytes(n, 8) == bytes(box, 8) &&
        sold >= 100000 && after > 0 && got >= raised && got < l.D && once && lotKept(l.lot, goods, l.currency, after, l.left) &&
        (l.erg || BigInt(n.value) >= l.share(l.lotErg, after) + 1000000)
    } else {
      val over = (raised - l.D).max(0)
      val ergStays = if (l.erg) BigInt(0) else l.share(l.lotErg, after)
      val ends = after >= 0 && sold >= 0 && got >= l.D && goods.forall(t => l.currency.contains(t.id)) && once && (l.erg || n.value >= 1000000L)
      val returned = o.back match {
        case Some(b) => b.contract.ergoTreeHex == borrowerTree(self.ctx).ergoTreeHex && bytes(b, 4).contains(self.id.getBytes.toSeq) &&
          BigInt(b.value) >= (if (l.erg) over else ergStays) && (l.erg || cashIn(b.tokens, l.currency).map(BigInt(_)).sum >= over) &&
          (after == 0 || lotKept(l.lot, b.tokens, l.currency, after, l.left))
        case None =>
          val dust = if (l.erg) over else ergStays
          (after == 0 || l.lot.isEmpty) && (l.erg || over == 0) && dust < 1000000 && BigInt(n.value) >= dust + (if (l.erg) l.D else BigInt(1000000))
      }
      ends && returned
    }
  }
  private implicit class InCtx(in: InputUTXO) { def ctx: BlockchainContext = current }
  private var current: BlockchainContext = _

  private def randomLoan(r: Random, currency: Option[ErgoId]): Loan = {
    val erg = currency.isEmpty
    val R = if (erg) 1000000L + rnd(r, if (r.nextBoolean()) 20000000L else 20000000000L) else 1L + rnd(r, if (r.nextInt(4) == 0) 5L else 200000L)
    val D = up(BigInt(R) * 110, 100).toLong
    val C = if (erg) 1000000L + rnd(r, D - 1000000L) else if (r.nextBoolean()) 0L else rnd(r, D)
    val left = r.nextInt(4) match { case 0 | 1 => 1000000000L; case 2 => 1L + rnd(r, 1000000000L); case _ => 1L + rnd(r, 200000L) }
    // At least what the earlier parts cost, and less than the debt, or the sale would be over.
    val least = up(BigInt(D - C) * (1000000000L - left), W).toLong
    val held = math.min(D - 1L, C + least + (if (left < 1000000000L && r.nextInt(3) == 0) rnd(r, math.max(1L, D - C - least)) else 0L))
    val lot = r.shuffle(ids).take(r.nextInt(4)).map(Token(_, amount(r)))
    Loan(R, Seq(15600L, 18000L, 30000L, 60000L, 9000L, rnd(r, 60001L))(r.nextInt(6)), C, left, held, r.nextInt(5) match { case 0 => 0L; case 1 => 60L * r.nextInt(4); case 2 => rnd(r, 100000L); case _ => rnd(r, 200L) },
      lot, if (erg) 0L else if (r.nextInt(3) == 0) rnd(r, 3000000L) else rnd(r, 50000000000L), currency)
  }

  for (currency <- Seq[Option[ErgoId]](None, Some(SigUSD))) property(s"a loan's own sale does what its documentation says, ${currency.fold("ERG")(_ => "SigUSD")}") {
    withCtx { ctx =>
      current = ctx
      compare(ctx, "loan") { (r, i) =>
        val l = randomLoan(r, currency)
        val began = T0
        val at = T0 + l.t.toInt
        val regs = Seq(bytesValue(Array.fill(32)(9.toByte)), byteValue(1)) ++ saleRegs(ctx, l.R, l.start, began, l.C, currency.fold(Array.emptyByteArray)(_.getBytes), l.left)
        def cash(n: BigInt): Seq[Token] = if (l.erg || n <= 0) Nil else Seq(Token(SigUSD, n.toLong))
        val mine = cash(l.held)
        val self = inputAt(UTXO(ZcStandardSpecBase.scripts(ctx).vault, if (l.erg) l.held else 1000000L + l.lotErg, Token(otherBondAsset, 2L) +: (if (r.nextBoolean()) l.lot ++ mine else mine ++ l.lot), regs, Some(at - r.nextInt(16))), ctx, 0)
        val after = count(r, l.left)
        val sold = BigInt(l.left) - after
        val raised = BigInt(l.held) + (if (sold >= 0) l.cost(after) else BigInt(0))
        val extra: BigInt = if (r.nextInt(4) == 0) BigInt(rnd(r, (l.D - l.held).toLong + 2L)) else 0
        val stay = if (after <= 0) Nil else l.lot.map(t => Token(t.id, l.share(t.amount, after).toLong))
        val ergStays = if (l.erg || after <= 0) BigInt(0) else l.share(l.lotErg, after)
        val paid = raised + extra
        val ending = paid >= l.D || r.nextInt(6) == 0
        val good = if (!ending) Offer(UTXO(self.toUTXO.contract, (if (l.erg) paid else ergStays + 1000000).toLong, self.tokens.head +: (stay ++ cash(paid)),
            regs.updated(3, longsValue(l.R, l.start, began, after, l.C)), Some(at)), None, after)
          else {
            val over = (raised - l.D).max(0)
            val dust = if (l.erg) over else ergStays
            val without = (after == 0 || l.lot.isEmpty) && (l.erg || over == 0) && dust < 1000000
            val bare = without && r.nextInt(3) > 0
            Offer(UTXO(self.toUTXO.contract, (if (l.erg) l.D else BigInt(1000000)).toLong + (if (bare) dust.toLong else 0L), self.tokens.head +: cash(l.D), regs.take(2), Some(at)),
              if (bare) None else Some(UTXO(borrowerTree(ctx), (if (l.erg) over else ergStays).toLong.max(1L), stay ++ cash(over), Seq(bytesValue(self.id.getBytes)))), after)
          }
        val o = edited(r, good, currency)
        val base = self.withCtxVar(0.toByte, ErgoValue.of(0))
        val in = (if (o.back.isDefined) base.withCtxVar(2.toByte, ErgoValue.of(1)) else base).withCtxVar(3.toByte, ErgoValue.of(o.after)).withCtxVar(8.toByte, liqVar(saleRule(ctx)))
        val tx = buildAt(ctx, at, in +: rich(ctx), o.next +: o.back.toSeq, executor(ctx).getAddress, burn = burnt(in +: rich(ctx), o.next +: o.back.toSeq))
        (s"$l, whole ${l.whole}, debt ${l.D}", tx, loanAllows(l, self, o, at), o)
      }
    }
  }
  /** The reserve or marker has no spare units, so what a change removes from it is burned. */
  private def burnt(ins: Seq[InputUTXO], outs: Seq[UTXO]): Seq[Token] = {
    val scarce = Seq(otherBondAsset, shareId, markerId)
    scarce.flatMap { id =>
      val have = ins.flatMap(_.tokens).filter(_.id == id).map(_.amount).sum - outs.flatMap(_.tokens).filter(_.id == id).map(_.amount).sum
      if (have > 0) Some(Token(id, have)) else None
    }
  }

  // ═══ AUCTIONED SHARES ═════════════════════════════════════════════════════

  private case class Backup(R: Long, opening: Long, floor: Long, h: Long, expiry: Long, last: Long, C: Long, left: Long, held: Long, t: Long,
                            lot: Seq[Token], lotErg: Long, currency: Option[ErgoId], state: Int) {
    val erg: Boolean = currency.isEmpty
    def share(n: Long, after: BigInt): BigInt = up(BigInt(n) * after, left)
  }
  private def randomBackup(r: Random, currency: Option[ErgoId], pool: Boolean): Backup = {
    val erg = currency.isEmpty
    val R = if (erg) 1000000L + rnd(r, if (r.nextBoolean()) 20000000L else 20000000000L) else 1L + rnd(r, if (r.nextInt(4) == 0) 5L else 200000L)
    val (o, f, h, e, last) = if (pool) {
      val e = 1L + r.nextInt(179); val o = Seq(11000L, 11000L, 20000L, rnd(r, 1000001L), 0L)(r.nextInt(5))
      (o, if (o == 11000L) 8000L else rnd(r, o + 1L), if (r.nextInt(3) == 0) 1L else 1L + rnd(r, e), e, 1L + rnd(r, 180L - e))
    } else {
      val h = Seq(60L, 1L, 1L + r.nextInt(500))(r.nextInt(3)); val o = Seq(11000L, 20000L, 1L + rnd(r, 1000000L))(r.nextInt(3))
      (o, if (o == 11000L) 8000L else rnd(r, o + 1L), h, h + r.nextInt(300), if (r.nextBoolean()) 100L else Long.MaxValue)
    }
    val state = if (pool || r.nextInt(3) > 0) 1 else 4
    // A share vault sells by its floor auction only with less than the floor in cash.
    val most = if (pool) 2L * R else if (state == 1) (up(BigInt(R) * f, 10000) - 1).toLong else 2L * R
    val C = if (most <= 0L) 0L else rnd(r, most + 1L)
    val left = if (state == 4) 1000000000L else r.nextInt(3) match { case 0 => 1000000000L; case 1 => 1L + rnd(r, 1000000000L); case _ => 1L + rnd(r, 200000L) }
    Backup(R, o, f, h, e, last, C, left, C + (if (left < 1000000000L) rnd(r, R) else 0L), r.nextInt(4) match { case 0 => 0L; case 1 => h * r.nextInt(4); case 2 => rnd(r, 400L); case _ => rnd(r, 190L) },
      r.shuffle(ids).take(r.nextInt(4)).map(Token(_, amount(r))), if (erg) 0L else if (r.nextInt(3) == 0) r.nextInt(150).toLong else rnd(r, 50000000000L), currency, state)
  }

  private def sharesPrice(b: Backup): BigInt = if (b.state == 4) { val (n, d) = fallen(BigInt(b.R) * b.opening, 10000, b.h, b.t, cap = 40); up(n, d) } // the script stops at 40 halvings, which its comments leave out
    else { val missing = BigInt(b.R) * b.opening - BigInt(b.C) * 10000
      val (n, d) = larger(fallen(missing, 10000, b.h, b.t), (missing * b.floor, BigInt(10000) * b.opening)); up(n, d) }

  private def sharesAllow(b: Backup, self: InputUTXO, o: Offer, at: Int): Boolean = {
    val (box, n) = (self.toUTXO, o.next)
    val carried = n.contract.ergoTreeHex == box.contract.ergoTreeHex && n.tokens.headOption.exists(t => t.id == box.tokens.head.id && t.amount == box.tokens.head.amount) &&
      Seq(4, 8).forall(i => bytes(n, i) == bytes(box, i)) && longs(n, 5) == longs(box, 5)
    longs(n, 7).filter(t => carried && t.size == 9) match {
      case None => false
      case Some(t) =>
        val after = BigInt(t(7))
        val sold = BigInt(b.left) - after
        val excess = b.state == 4
        val stays = if (excess) b.lot.filter(_.amount >= b.last) else if (after == 0) Nil else b.lot
        val ergStays = if (b.erg) BigInt(0) else if (excess) (if (b.lotErg >= b.last) BigInt(b.lotErg) else BigInt(0)) else if (after == 0) BigInt(0) else b.share(b.lotErg, after)
        val cash = cashIn(n.tokens.tail, b.currency)
        val paid: BigInt = (if (b.erg) BigInt(n.value) else cash.map(BigInt(_)).sum) - b.held
        val size = if (excess) W else sold
        after >= 0 && t == longs(box, 7).get.updated(7, t(7)) && byte(n, 6).contains((if (after == 0) 2 else 1).toByte) &&
          (after == 0 || (!excess && sold >= 100000)) && (!excess || b.t < b.expiry) && cash.size <= 1 &&
          lotKept(stays, n.tokens.tail, b.currency, if (excess) 1 else after, if (excess) 1 else b.left) &&
          (b.erg || BigInt(n.value) >= ergStays + 1000000) && paid * W >= sharesPrice(b) * size
    }
  }

  for (currency <- Seq[Option[ErgoId]](None, Some(SigUSD))) property(s"auctioned shares sell as their documentation says, ${currency.fold("ERG")(_ => "SigUSD")}") {
    withCtx { ctx =>
      current = ctx
      compare(ctx, "shares") { (r, i) =>
        val b = randomBackup(r, currency, pool = false)
        val at = T0 + b.t.toInt
        def cash(n: BigInt): Seq[Token] = if (b.erg || n <= 0) Nil else Seq(Token(SigUSD, n.toLong))
        val terms = Seq(b.R, b.opening, b.floor, b.h, b.expiry, b.last, T0.toLong, b.left, b.C)
        def regs(state: Int, after: Long): Seq[ErgoValue[_]] = Seq(bytesValue(otherBondAsset.getBytes), longsValue(1000L, 1000L, minFee), byteValue(state.toByte),
          longsValue(terms.updated(7, after): _*), bytesValue(currency.fold(Array.emptyByteArray)(_.getBytes)))
        val self = inputAt(UTXO(exchange(ctx).dutchVault, if (b.erg) b.held else 1000000L + b.lotErg, Token(shareId, 1001L) +: (cash(b.held) ++ b.lot), regs(b.state, b.left)), ctx, 0)
        val after = if (b.state == 4 && r.nextInt(5) > 0) 0L else count(r, b.left)
        val price = sharesPrice(b)
        val paid = if (b.state == 4) price else up(price * (BigInt(b.left) - after).max(0), W)
        val stay = if (b.state == 4) b.lot.filter(_.amount >= b.last) else if (after <= 0) Nil else b.lot.map(t => Token(t.id, b.share(t.amount, after).toLong))
        val ergStays = if (b.erg) BigInt(0) else if (b.state == 4) (if (b.lotErg >= b.last) BigInt(b.lotErg) else BigInt(0)) else if (after <= 0) BigInt(0) else b.share(b.lotErg, after)
        val o = edited(r, Offer(UTXO(self.toUTXO.contract, (if (b.erg) paid + b.held else ergStays + 1000000).toLong, self.tokens.head +: (stay ++ cash(paid + b.held)),
          regs(if (after == 0) 2 else 1, after), Some(at)), None, after), currency)
        val in = self.withCtxVar(0.toByte, ErgoValue.of(0))
        val tx = buildAt(ctx, at, in +: rich(ctx), Seq(o.next), executor(ctx).getAddress, burn = burnt(in +: rich(ctx), Seq(o.next)))
        (s"$b, price $price", tx, sharesAllow(b, self, o, at), o)
      }
    }
  }

  // ═══ A POOL'S PART ════════════════════════════════════════════════════════

  private def poolPrice(b: Backup): BigInt = {
    val missing = BigInt(b.R) * b.opening - BigInt(b.C) * 10000
    val end = b.expiry + b.last
    if (missing <= 0 || b.t >= end) BigInt(0)
    else if (b.t > b.expiry) up(missing * b.floor * (end - b.t), BigInt(10000) * b.opening * b.last)
    else { val (n, d) = larger(fallen(missing, 10000, b.h, b.t), (missing * b.floor, BigInt(10000) * b.opening)); up(n, d) }
  }

  private def poolAllows(w: World, b: Backup, self: InputUTXO, o: Offer): Boolean = {
    val (box, n) = (self.toUTXO, o.next)
    val own = w.terms(15) + 1000000L
    val carried = n.contract.ergoTreeHex == box.contract.ergoTreeHex && n.tokens.headOption.exists(t => t.id == box.tokens.head.id && t.amount == 1L) &&
      bytes(n, 7) == bytes(box, 7) && longs(n, 8) == longs(box, 8) && bytes(n, 6).contains(Nil) && n.value >= own
    if (!carried) return false
    val goods = n.tokens.tail
    val cash = cashIn(goods, b.currency)
    val paid: BigInt = if (b.erg) BigInt(n.value) - box.value else cash.map(BigInt(_)).sum - b.held
    val price = poolPrice(b)
    byte(n, 9) match {
      case Some(2) => bytes(n, 4).contains(Nil) && bytes(n, 5).contains(Nil) && goods.size == cash.size && cash.size <= 1 && paid * W >= price * b.left
      case Some(1) =>
        bytes(n, 5) == bytes(box, 5) && bytes(n, 4).flatMap(eight).exists { a =>
          val after = BigInt(a)
          val sold = BigInt(b.left) - after
          price > 0 && after > 0 && sold >= 100000 && cash.size <= 1 && lotKept(b.lot, goods, b.currency, after, b.left) &&
            (b.erg || BigInt(n.value) - own >= b.share(b.lotErg, after)) && paid * W >= price * sold
        }
      case _ => false
    }
  }

  for (kind <- kinds) property(s"$kind a pool's part sells as its documentation says") {
    withCtx { ctx =>
      current = ctx
      val w = World(ctx, kind)
      val currency = if (w.erg) None else Some(SigUSD)
      compare(ctx, "pool") { (r, i) =>
        val b = randomBackup(r, currency, pool = true)
        val at = T0 + b.t.toInt
        val own = w.terms(15) + 1000000L
        def cash(n: BigInt): Seq[Token] = if (b.erg || n <= 0) Nil else Seq(Token(SigUSD, n.toLong))
        val terms = longsValue(b.R, b.R / 2, minFee, w.terms(15), b.opening, b.floor, b.h, b.expiry, b.last, T0.toLong, 1L, 5000000L, b.R, 0L)
        def regs(state: Int, after: Long): Seq[ErgoValue[_]] = (if (state == 1) Seq(w.count(after), w.count(b.C), emptyBytes) else Seq(emptyBytes, emptyBytes, emptyBytes)) ++
          Seq(w.slotIds(), terms, byteValue(state.toByte))
        val self = inputAt(UTXO(w.c.slot, if (b.erg) own + 1000000L + b.held else own + b.lotErg, Token(markerId, 1L) +: (cash(b.held) ++ b.lot), regs(1, b.left)), ctx, 0)
        val after = count(r, b.left)
        val price = poolPrice(b)
        val paid = up(price * (BigInt(b.left) - after).max(0), W)
        val stay = if (after <= 0) Nil else b.lot.map(t => Token(t.id, b.share(t.amount, after).toLong))
        val ergStays = if (b.erg || after <= 0) BigInt(0) else b.share(b.lotErg, after)
        val o = edited(r, Offer(UTXO(self.toUTXO.contract, (if (b.erg) paid + self.value else ergStays + own).toLong, self.tokens.head +: (cash(paid + b.held) ++ stay),
          regs(if (after == 0) 2 else 1, after), Some(at)), None, after), currency)
        val in = self.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(8.toByte, liqVar(w.settlement))
        val tx = buildAt(ctx, at, in +: rich(ctx), Seq(o.next), executor(ctx).getAddress, burn = burnt(in +: rich(ctx), Seq(o.next)))
        (s"$b, price $price", tx, poolAllows(w, b, self, o), o)
      }
    }
  }

  // ═══ WHO DECIDES WHAT THE VAULT IS ════════════════════════════════════════

  private case class Debtor(kind: Kind, early: Boolean, R: Long, terms: Seq[Long], fee: Long, maturity: Long, nano: Long, collateral: Seq[Token], at: Int,
                            price: Long, created: Int, pools: Int) {
    val erg: Boolean = kind == ErgBond
    val currency: Option[ErgoId] = if (erg) None else Some(SigUSD)
    val D: BigInt = up(BigInt(R) * 110, 100)
    val held: BigInt = if (erg) nano else collateral.filter(_.id == SigUSD).map(t => BigInt(t.amount)).sum
    val others: Seq[Token] = collateral.filterNot(t => currency.contains(t.id))
    val matured: Boolean = at >= maturity
    /** Under its ratio, by one fresh oracle: collateral at $1 for SigUSD, against the repayment. */
    val under: Boolean = early && pools == 1 && terms.size >= 2 && {
      val usd = collateral.filter(_.id == SigUSD).map(t => BigInt(t.amount)).sum
      val worth = BigInt(nano) * 100 + usd * price
      val owed = BigInt(R) * (if (erg) 100L else price)
      terms(1) >= 1 && terms(1) <= 100000 && price > 0 && created <= at && at - created <= terms(1) && worth * 10000 < owed * terms.head
    }
    val open: Boolean = matured || under
    /** 300% to 600% as the borrower chose, or 1.2 times the ratio, at least 300% beside a token without a price. */
    lazy val start: Long = if (matured) terms.lift(if (early) 3 else 0).getOrElse(30000L).max(30000L).min(60000L) else {
      val tight = (BigInt(terms.head) * 12 / 10).min(60000).toLong
      if (others.exists(_.id != SigUSD)) tight.max(30000L) else tight
    }
  }

  private def settlesRight(d: Debtor, bond: InputUTXO, o: Offer): Boolean = {
    val v = o.next
    val host = v.contract.ergoTreeHex == ZcStandardSpecBase.scripts(current).vault.ergoTreeHex && v.tokens.headOption.exists(t => t.id == otherBondAsset && t.amount == 2L) &&
      bytes(v, 4).contains(bond.id.getBytes.toSeq) && byte(v, 5).contains(1.toByte)
    if (!host || !d.open || !v.creationHeight.exists(_ >= d.at - 15)) return false
    val plain = v.registers.size == 2
    val goods = v.tokens.tail
    if (d.held >= d.D) {
      val paid = if (d.erg) goods.isEmpty && BigInt(v.value) >= d.D else goods.size == 1 && goods.head.id == SigUSD && BigInt(goods.head.amount) >= d.D && v.value >= 1000000L
      val restErg = if (d.erg) BigInt(d.nano) - d.D else BigInt(d.nano) - 1000000
      val restUnits = if (d.erg) BigInt(0) else d.held - d.D
      plain && paid && (o.back match {
        case Some(b) => b.contract.ergoTreeHex == borrowerTree(current).ergoTreeHex && bytes(b, 4).contains(bond.id.getBytes.toSeq) && BigInt(b.value) >= restErg &&
          cashIn(b.tokens, d.currency).map(BigInt(_)).sum >= restUnits && b.tokens.filterNot(t => d.currency.contains(t.id)).map(t => t.id -> t.amount) == d.others.map(t => t.id -> t.amount)
        case None => d.others.isEmpty && restUnits == 0 && restErg < 1000000 && v.value >= d.nano
      })
    } else v.value >= d.nano && v.tokens.map(t => t.id -> t.amount) == bond.tokens.map(t => t.id -> t.amount) && {
      if (d.others.isEmpty && (d.erg || d.nano <= 1000000L)) plain
      else bytes(v, 6).contains(saleRule(current).hashedValueBytes.toSeq) && longs(v, 7).exists(t => t.size == 5 && t(2) >= d.at - 8 && t(2) <= d.at &&
        t == Seq(d.R, d.start, t(2), 1000000000L, d.held.toLong)) &&
        bytes(v, 8).contains((hashOf(borrowerTree(current)) ++ d.currency.fold(Array.emptyByteArray)(_.getBytes)).toSeq)
    }
  }

  private def randomDebtor(r: Random, kind: Kind, early: Boolean): Debtor = {
    val erg = kind == ErgBond
    val R = if (erg) 1000000L + rnd(r, 9000000000L) else 1L + rnd(r, if (r.nextInt(4) == 0) 5L else 3000L)
    val D = up(BigInt(R) * 110, 100).toLong
    def near(n: Long): Long = r.nextInt(5) match { case 0 => n; case 1 => n - 1L; case 2 => n + 1L; case _ => 1L + rnd(r, 2L * n) }
    val price = 100000000L + rnd(r, 900000000L)
    val ratio = Seq(9000L, 13000L, 15000L, 24999L, 25010L, 49999L, 50000L, 90000L, 11000L + rnd(r, 60000L))(r.nextInt(9))
    val chosen = Seq(0L, 29999L, 30001L, 45000L, 60001L, Long.MaxValue, Long.MinValue)(r.nextInt(7))
    val terms = if (early) Seq(ratio, Seq(30L, 1L, 100000L, 0L, 100001L)(r.nextInt(5))).take(if (r.nextInt(8) == 0) r.nextInt(2) else 2) else Nil
    val full = if (early) (if (terms.size == 2 && r.nextBoolean()) terms ++ Seq(16000L, chosen) else terms) else if (r.nextBoolean()) Seq(chosen) else Nil
    val nano = math.max(1000000L, if (erg) near(D) else r.nextInt(4) match { case 0 => 1000000L; case 1 => 1000001L; case 2 => 1999999L + r.nextInt(2); case _ => rnd(r, 60000000000L) })
    val cash = if (r.nextInt(3) == 0) Nil else Seq(Token(SigUSD, math.max(1L, if (erg) rnd(r, 3000L) else near(D))))
    val collateral = r.shuffle(cash ++ r.shuffle(ids).take(Seq(0, 0, 1, 2)(r.nextInt(4))).map(Token(_, amount(r))))
    val at = 200000
    Debtor(kind, early, R, full, Seq(0L, 5000000L)(r.nextInt(2)), at + Seq(-5000, 0, 0, 1, 1000)(r.nextInt(5)).toLong, nano, collateral, at,
      if (r.nextInt(12) == 0) -price else price, at - Seq(0, 0, 1, 29, 30, 31, -1)(r.nextInt(7)), Seq(1, 1, 1, 1, 0, 2)(r.nextInt(6)))
  }

  for (kind <- kinds; early <- Seq(false, true)) property(s"$kind the ${if (early) "oracle" else "auction"} rule makes the vault its documentation describes, and no other") {
    withCtx { ctx =>
      current = ctx
      val rule = if (early) ZcStandardSpecBase.scripts(ctx).oracle else ZcStandardSpecBase.scripts(ctx).auction
      val seen = scala.collection.mutable.Map.empty[String, Int].withDefaultValue(0)
      compare(ctx, "liquidation") { (r, i) =>
        val d = randomDebtor(r, kind, early)
        val data = Seq(d.R, 1000000L, 1000000L, d.maturity, 0L, 2000000L, 0L) ++ d.terms
        val bond = inputAt(UTXO(bondOf(ctx, kind), d.nano + d.fee, Token(otherBondAsset, 2L) +: d.collateral, Seq(bytesValue(otherBondAsset.getBytes),
          bytesValue(hashOf(borrowerTree(ctx))), longsValue(data: _*), org.lithosprotocol.sigmafi.app.Protocol.tokensValue(if (d.erg) Nil else Seq(Token(SigUSD, 1L))),
          bytesValue(rule.hashedValueBytes), longsValue(d.fee, 1L, d.maturity)), Some(d.at - 100)), ctx, 0)
        val head = Seq(bytesValue(bond.id.getBytes), byteValue(1))
        val vault = ZcStandardSpecBase.scripts(ctx).vault
        val sale = saleRegs(ctx, d.R, if (d.matured || d.terms.nonEmpty) d.start else 30000L, d.at - Seq(0, 0, 8, 9, -1)(r.nextInt(5)), d.held.toLong, d.currency.fold(Array.emptyByteArray)(_.getBytes))
        val stamp = Some(d.at - Seq(0, 0, 0, 15, 16)(r.nextInt(5)))
        val good = if (d.held >= d.D) {
          val restErg = (if (d.erg) BigInt(d.nano) - d.D else BigInt(d.nano) - 1000000).toLong
          val rest = d.others ++ (if (!d.erg && d.held > d.D) Seq(Token(SigUSD, (d.held - d.D).toLong)) else Nil)
          val bare = rest.isEmpty && restErg < 1000000L && r.nextBoolean()
          Offer(UTXO(vault, if (bare) d.nano else if (d.erg) d.D.toLong else 1000000L, Token(otherBondAsset, 2L) +: (if (d.erg) Nil else Seq(Token(SigUSD, d.D.toLong))), head, stamp),
            if (bare) None else Some(UTXO(borrowerTree(ctx), math.max(1L, restErg), rest, Seq(bytesValue(bond.id.getBytes)))), 0L)
        } else Offer(UTXO(vault, d.nano, bond.tokens, if (d.others.isEmpty && (d.erg || d.nano <= 1000000L)) head else head ++ sale, stamp), None, 0L)
        // Beyond the usual changes: another kind of vault than the one due, and rules the expression never named.
        val o0 = edited(r, good, d.currency)
        val o = r.nextInt(8) match {
          case 0 => o0.copy(next = o0.next.setRegs(head ++ sale: _*), note = "on sale" :: o0.note)
          case 1 => o0.copy(next = o0.next.setRegs(head: _*), note = "plain" :: o0.note)
          case 2 => o0.copy(next = o0.next.setRegs(head ++ (bytesValue(alwaysTrue(ctx).hashedValueBytes) +: sale.tail).take(1 + r.nextInt(3)): _*), note = "a rule of the sender's" :: o0.note)
          case 3 => o0.copy(next = o0.next.setRegs(head ++ Seq(ErgoValue.of(1), longsValue(1L), byteValue(1)).take(1 + r.nextInt(3)): _*), note = "R6 of another type" :: o0.note)
          case _ => o0
        }
        val oracles = (0 until d.pools).map(k => inputAt(UTXO(org.lithosprotocol.sigmafi.mutations.Contract.SIGMA_TRUE, minBox, Seq(Token(ZcStandardSpecBase.OracleNFT, 1L)),
          Seq(ErgoValue.of(d.price), ErgoValue.of(1)), Some(d.created)), ctx, 20 + k))
        val base = bond.withCtxVar(0.toByte, liqVar(rule)).withCtxVar(1.toByte, ErgoValue.of(0))
        val in = if (o.back.isDefined) base.withCtxVar(2.toByte, ErgoValue.of(1)) else base
        val tx = buildAt(ctx, d.at, in +: rich(ctx), o.next +: o.back.toSeq, executor(ctx).getAddress, dataInputs = oracles, burn = burnt(in +: rich(ctx), o.next +: o.back.toSeq))
        val expected = settlesRight(d, bond, o)
        if (expected) seen((if (d.matured) "matured, " else "early, ") + (if (d.held >= d.D) "split" else if (o.next.registers.size > 2) "sale" else "whole")) += 1
        (s"$d, start ${if (d.matured || d.terms.nonEmpty) d.start else 0L}, debt ${d.D}, open ${d.open}", tx, expected, o)
      }
      info(seen.toSeq.sorted.map { case (k, n) => s"$k $n" }.mkString("; "))
    }
  }
}
