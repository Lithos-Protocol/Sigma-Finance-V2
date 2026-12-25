package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

import java.nio.file.{Files, Paths}
import scala.collection.JavaConverters._

/**
 * From 1051200 blocks of age the node may spend a box for storage rent without running its script. So no ZC or series
 * contract may take an input that old as its owner's consent, nor an order that old as proof of a bond.
 */
class StorageRentAgeSpec extends SeriesSuite {
  import BondSpecBase._

  private val RentAge = 1051200
  /** Late enough for a box of that age, which the mocked chain's own height is not. */
  override protected val maturity = 1200000
  private val at0 = 1190000
  private val forSale = Token(ErgoId.create("5a" * 32), 100L)

  for (kind <- kinds) {
    property(s"$kind owner checks: an owner's box one block under the storage-rent age is consent, and at that age it is not") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val set = ZcStandardSpecBase.compiled(ctx)
        val f = flow(ctx, kind)
        val owner = bytesValue(hashOf(lenderTree(ctx)))
        val names = eip4()
        val held = Seq(forSale)
        def box(c: org.lithosprotocol.sigmafi.mutations.Contract, regs: ErgoValue[_]*): UTXO = UTXO(c, 5 * minBox, held, regs)
        val cases: Seq[(String, UTXO, ErgoProver)] = Seq(
          ("Order", f.order, f.owner),
          ("PricedOrder", f.order.setContract(w.zc.pricedOrder), f.owner),
          ("LendOffer", box(w.zc.offer, owner), lender(ctx)),
          ("SaleOrder", box(w.zc.saleOrder, owner), lender(ctx)),
          ("PricedAsk", box(w.zc.pricedAsk, owner), lender(ctx)),
          ("LotAuction", box(w.zc.lotAuction, owner), lender(ctx)),
          ("WrapMint", box(set.wrapMint, owner), lender(ctx)),
          ("FractionalMint", box(set.fractionalMint, names :+ owner: _*), lender(ctx)),
          ("DutchAuctionMint", box(w.zc.dutchMint, names :+ owner: _*), lender(ctx)),
          ("Series PoolMint", box(w.c.mint, names :+ bytesValue(hashOf(lenderTree(ctx)) ++ w.rules().bytes): _*), lender(ctx)),
          ("Series PoolIntent", w.intent(0L, minBox, 1).toUTXO, lender(ctx)),
          ("Series LithosOrder", box(w.c.lithosOrder, owner, bytesValue(Array.fill[Byte](64)(1)), longsValue(1, 1, 1, 1, 0)), lender(ctx)))
        def cancel(b: UTXO, by: ErgoProver, age: Int): UnsignedTransaction = buildAt(ctx, at0,
          Seq(inputAt(b, ctx, 0), inputAt(UTXO(contractOf(by), slack).setCreationHeight(at0 - age), ctx, 9)),
          Seq(UTXO(contractOf(by), b.value, b.tokens)), by.getAddress)
        cases.foreach { case (name, b, by) => withClue(s"$name: ") {
          accepts(by, cancel(b, by, RentAge - 1))
          rejectsAtSigning(by, cancel(b, by, RentAge))
        } }

        // Extinguish: the bond gives up everything to its borrower and the holder of the third unit.
        val bond = output(filled(f), 1)
        val unit = inputAt(UTXO(org.lithosprotocol.sigmafi.mutations.Contract.SIGMA_TRUE, minBox, Seq(Token(f.asset, 1L))), ctx, 13)
        def extinguish(age: Int): UnsignedTransaction = buildAt(ctx, at0,
          Seq(bond, unit, inputAt(UTXO(borrowerTree(ctx), slack).setCreationHeight(at0 - age), ctx, 9)),
          Seq(UTXO(borrowerTree(ctx), bond.value, f.collateral)), f.owner.getAddress, burn = Seq(Token(f.asset, 3L)))
        accepts(f.owner, extinguish(RentAge - 1))
        rejectsAtSigning(f.owner, extinguish(RentAge))
      }
    }

    property(s"$kind series purchases: the issuing order must be under the storage-rent age, new bond or bought from an ask") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        def heightAt(created: Int, age: Int): Int = created + age
        def fill(age: Int): (Flow, UnsignedTransaction) = {
          val h = heightAt(w.order().orderIn.input.getCreationHeight, age)
          val f = moveFill(w.order(expiry = h + 500L), h)
          f -> w.fill(f, w.poolIn())
        }
        accepts(w.runner, fill(RentAge - 1)._2)
        val (old, refused) = fill(RentAge)
        accepts(old.holder, standardFillTx(old)) // The order itself still fills, so only the series refuses.
        rejectsAtSigning(w.runner, refused)

        val l = Listing(w, w.terms(4), expiry = maturity)
        def buy(age: Int): UnsignedTransaction = {
          val h = heightAt(l.f.orderIn.input.getCreationHeight, age)
          l.buy(start = h, height = h, oracle = oracleBox(l.f, created = h))
        }
        accepts(w.runner, buy(RentAge - 1))
        rejectsAtSigning(w.runner, buy(RentAge))
      }
    }
  }

  for (kind <- kinds) property(s"$kind series boxes: a pool at the storage-rent age vouches for no resting order and collects no loan") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      def redeem(age: Int): UnsignedTransaction = {
        val pool = inputAt(w.pool(shares = maxShares).setCreationHeight(maturity - age), ctx, 1)
        val ask = w.intent(1L, 1L, 2, minimum = 0L)
        w.batch(pool, Seq(ask), Seq(tagged(lenderTree(ctx), minBox, ask.id)), Some(pool.toUTXO.addToken(Token(lpId, 1L))), maturity)
      }
      accepts(w.runner, redeem(RentAge - 1))
      rejectsAtSigning(w.runner, redeem(RentAge))

      val face = if (w.erg) 100000000L else 100L
      val price = face * 9 / 10
      def sweep(age: Int): UnsignedTransaction = {
        val pool = inputAt(w.pool(state = Seq(1L, face, price, w.slope(face, price, w.h), w.terms(4))).setCreationHeight(maturity - age), ctx, 0)
        val slot = inputAt(w.settled(Cash, face, face, price = price), ctx, 2)
        w.sweep(pool, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else face, maturity)
      }
      accepts(w.runner, sweep(RentAge - 1))
      rejectsAtSigning(w.runner, sweep(RentAge))
    }
  }

  property("sources: every check that takes another input as an owner's consent limits its age") {
    val files = Files.walk(Paths.get("contracts/bonds")).iterator().asScala
      .filter(p => p.getFileName.toString.matches("ZC_(Standard|Series)_.*\\.ergo")).toSeq
    val checks = files.flatMap { p =>
      val code = new String(Files.readAllBytes(p), "UTF-8").replaceAll("//[^\n]*", "")
      // An input matched by a script hash that is not one of the contract's own constants names a person.
      "(?s)INPUTS\\.exists \\{ \\(b: Box\\) =>(.*?)\\}".r.findAllMatchIn(code).map(_.group(1))
        .filter(b => "propositionBytes\\) == [a-z]".r.findFirstIn(b).isDefined).map(p.getFileName.toString -> _)
    }
    checks.map(_._1).toSet.size should be >= 13
    // The same for a series pool or a lead order whose script another box relies on.
    Seq("ZC_Series_PoolIntent.ergo" -> "b", "ZC_Series_BondSlot.ergo" -> "pool", "ZC_Series_LithosOrder.ergo" -> "pool",
      "ZC_Series_LithosOrder.ergo" -> "lead").foreach { case (name, input) =>
      withClue(s"$name, $input: ")(new String(Files.readAllBytes(Paths.get(s"contracts/bonds/series/$name")), "UTF-8")
        .replaceAll("//[^\n]*", "") should include(s"$input.creationInfo._1 > HEIGHT - 1051200"))
    }
    checks.foreach { case (name, body) => withClue(s"$name: ")(body should include("b.creationInfo._1 > HEIGHT - 1051200")) }
  }
}
