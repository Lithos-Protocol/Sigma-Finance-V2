package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.ergoplatform.appkit.ErgoValue
import org.ergoplatform.sdk.ErgoId
import scorex.util.encode.Base16
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.util.Try

/**
 * A Dutch-pair vault's auction terms: prices in basis points of the repayment, a length and an expiry in blocks
 * from the auction's start, and the in-kind threshold: the auction opens only when some lot item holds fewer raw
 * units than it. `StandardProtocol.SelectiveThreshold` (100) is Selective, `DutchThreshold` (Long max) is Dutch.
 */
case class AuctionTerms(openingBps: Long, floorBps: Long, length: Long, expiry: Long, threshold: Long) {
  def longs: Seq[Long] = Seq(openingBps, floorBps, length, expiry, threshold)
  def selective: Boolean = threshold != StandardProtocol.DutchThreshold
  def kind: String = if (selective) "Selective" else "Dutch"
  def describe: String =
    (if (!selective) "after a liquidation any collateral not already in the repayment asset is auctioned"
     else if (threshold == StandardProtocol.SelectiveThreshold) "after a liquidation the collateral is auctioned " +
       "only if some item holds fewer than 100 raw units, otherwise holders are paid in kind"
     else s"after a liquidation the collateral is auctioned only if some item holds fewer than $threshold raw units, " +
       "otherwise holders are paid in kind") +
      s"; the auction falls from ${Units.percent(openingBps)} to ${Units.percent(floorBps)} of the repayment over " +
      s"$length blocks and holds there until $expiry blocks after it opens, when holders may take it in kind" +
      (if (openingBps > 0L) s"; if the vault already holds the floor, thin items are sold in an excess auction falling " +
        s"from ${Units.percent(openingBps)} of the repayment to nothing over $length blocks, then paid in kind"
       else "")
}

object AuctionTerms {
  def fromLongs(s: Seq[Long]): Option[AuctionTerms] =
    if (s.size == 5) Some(AuctionTerms(s(0), s(1), s(2), s(3), s(4))) else None
}

/**
 * What a share request commits to: N shares, the batching fees, the share token's EIP-4, and an auction. The
 * count defaults to zcs1's 100,000,000; a name, description or decimals left out is zcs1's (StandardMetadata).
 */
case class ShareTerms(shares: Long = StandardMetadata.ShareCount, pullFee: Long, mintFee: Long,
                      name: Option[String] = None, description: Option[String] = None, decimals: Option[String] = None,
                      auction: Option[AuctionTerms] = None) {
  def longs: Seq[Long] = Seq(shares, pullFee, mintFee) ++ auction.toSeq.flatMap(_.longs)

  /** The (name, description, decimals) to commit: `standard`, with any field given here in its place. */
  def metadata(standard: Seq[String]): Seq[String] =
    Seq(name.getOrElse(standard(0)), description.getOrElse(standard(1)), decimals.getOrElse(standard(2)))

  /** Where these terms depart from zcs1, for a command's notes. */
  def departures(standard: Seq[String]): Seq[String] =
    (if (shares != StandardMetadata.ShareCount)
      Seq(s"NONSTANDARD share count: zcs1 uses ${StandardMetadata.ShareCount}, so that 1.0 shares is 1% of the bond")
    else Seq.empty) ++
      (if (metadata(standard) != standard) Seq(s"NONSTANDARD metadata: zcs1 writes '${standard(0)}', '${standard(1)}', " +
        s"${standard(2)} decimals") else Seq.empty)
}

/**
 * Fractional and Dutch auction shares: depositing a bond unit into a mint request, minting (anyone, for the
 * mint fee), pulling a settled bond into the share vault (anyone, for the pull fee), buying a Dutch
 * auction's lot (anyone), and claiming with shares.
 */
trait StandardShares extends AppBase { self: StandardApp =>

  import StandardProtocol._

  def shareRequests(): Seq[StdShareRequest] =
    (decoded(nodeApi.unspentByErgoTree(protocol.contracts.fractionalMint.ergoTreeHex)) ++
      decoded(nodeApi.unspentByTemplateHash(Base16.encode(protocol.dutchMintTemplateHash)))).flatMap(protocol.asShareRequest)

  def shareVaults(): Seq[StdShareVault] =
    (decoded(nodeApi.unspentByErgoTree(protocol.contracts.fractionalVault.ergoTreeHex)) ++
      decoded(nodeApi.unspentByErgoTree(protocol.contracts.dutchVault.ergoTreeHex))).flatMap(protocol.asShareVault)

  /**
   * A share's vault: the box holding N+1 of it under a share vault script. That proves nothing on its own, since
   * anyone can send N+1 of a token they minted to a vault address; see `shareVerified`.
   */
  def shareVault(shareId: ErgoId): Option[StdShareVault] =
    decoded(nodeApi.unspentByTokenId(shareId.toString)).flatMap(protocol.asShareVault).find(_.shareId == shareId)

  /**
   * Whether a share vault's token is genuine, as ZC_Standard_LendOffer checks it on chain: the box whose id is the
   * share id was spent as a standard share mint request (ZC_Standard_FractionalMint for a plain vault, the Dutch mint
   * of the vault's currency for a Dutch one) holding this vault's bond unit with this vault's share count, and that
   * bond asset was minted by a standard order. The mint fixed the supply at 2N+1 with N+1 in this vault.
   */
  def shareVerified(v: StdShareVault): Boolean =
    spentOrigin(v.shareId.toString).flatMap(protocol.asShareRequest).exists { req =>
      req.bondAsset == v.bondAsset && req.shares == v.n &&
        (if (v.dutch) req.dutch.exists(_.token == v.currencyToken) else req.dutch.isEmpty)
    } && assetMarket(v.bondAsset).isDefined

  /** A share's vault, only when the share is genuine (`shareVerified`). */
  def verifiedShareVault(shareId: ErgoId): Option[StdShareVault] = shareVault(shareId).filter(shareVerified)

  /** The market a bond asset belongs to, read from the order that minted it, which also proves it genuine. */
  def assetMarket(asset: ErgoId): Option[Market] =
    spentOrigin(asset.toString).flatMap(b => protocol.orderMarket(b.input.getErgoTree))

  /**
   * The box holding a bond asset's 2-unit reserve: the live bond, or the vault its settlement paid. A Dutch
   * mint reads the repayment from it; for a settled bond, from the bond box the vault names.
   */
  private[standard] def bondState(asset: ErgoId): (InputUTXO, Long, Option[Array[Byte]]) = {
    val holders = decoded(nodeApi.unspentByTokenId(asset.toString)).filter(_.tokens.headOption.contains(Token(asset, 2L)))
    holders.flatMap(protocol.asBond).headOption match {
      case Some(bond) => (bond.box, bond.repayment, None)
      case None =>
        val settled = holders.flatMap(protocol.asSettlement).headOption
          .getOrElse(fail(s"no live bond or bond vault holds the reserve of $asset"))
        val bondBox = nodeApi.boxById(Base16.encode(settled.bondId)).flatMap(j => Try(NodeJson.box(j)).toOption)
          .getOrElse(fail("the node's index has no record of the settled bond box"))
        val repayment = longsReg(bondBox, 6).filter(_.nonEmpty).map(_(0)).getOrElse(fail("the settled bond has no terms"))
        (settled.box, repayment, Some(bondBox.bytes))
    }
  }

  // ═══ REQUEST, MINT, CANCEL ════════════════════════════════════════════════

  /**
   * Deposit a bond unit this wallet holds into a mint request, owned by this wallet. Any batcher then mints
   * N shares to this wallet for the mint fee. With auction terms, the request is the market's Dutch mint.
   */
  def fractionalize(assetId: String, t: ShareTerms): Prepared = {
    val asset = Try(ErgoId.create(assetId)).getOrElse(fail(s"$assetId is not a token id"))
    if (!walletHolds(asset)) fail(s"this wallet does not hold bond asset $assetId")
    if (t.shares < 1L || t.shares > 1000000000L) fail("the share count must be 1 to 1000000000")
    if (t.pullFee < MinBatchingFee || t.mintFee < MinBatchingFee) fail(s"the pull and mint fees must each be at least ${Fmt.erg(MinBatchingFee)}")
    val market = assetMarket(asset).getOrElse(fail(s"$assetId was not minted by a standard order"))
    t.auction.foreach { a =>
      checkAuction(a)
      val holders = decoded(nodeApi.unspentByTokenId(asset.toString)).filter(_.tokens.headOption.contains(Token(asset, 2L)))
      val collateralCount = holders.flatMap(protocol.asBond).headOption.map(_.collateral.size)
        .orElse(holders.flatMap(protocol.asSettlement).headOption.map(_.proceeds.size))
      collateralCount.filter(_ > MaxCollateralTokens).foreach { n =>
        fail(s"bond $asset carries $n distinct collateral tokens (over the $MaxCollateralTokens-token limit for " +
          "Dutch/Selective share vaults to pull under Ergo's 4,096-byte box limit)")
      }
    }
    val script = if (t.auction.isDefined) protocol.loan(market).dutchMint else protocol.contracts.fractionalMint
    // zcs1 names the bond in the shares' metadata when the writer knows it, as here.
    val standard = StandardMetadata.shares(market, t.auction, bondFacts(asset))
    val metadata = t.metadata(standard)
    // Registers are dense: R4 to R6 carry a copy of the metadata so R7 to R9 can be set.
    val request = UTXO(script, 2L * MinBox + t.pullFee + t.mintFee, Seq(Token(asset, 1L)),
      metadata.map(utf8Value) ++ Seq(bytesValue(hashOf(myTree)), longsValue(t.longs: _*), textsValue(metadata: _*)))
    prepare(s"Fractionalize $assetId", plan(Seq.empty, Seq(request)), Seq(
      s"${t.shares} shares of bond $asset ($market), named '${metadata(0)}' with ${metadata(2)} decimals") ++
      t.departures(standard) ++ Seq(
      t.auction.fold("WARNING: a plain fractional vault: after a liquidation holders are paid in kind, and a token " +
        "too thin to split goes to the last claimant. Lend offers do not buy these shares")(a => s"${a.kind}: ${a.describe}")) ++
      sharesWarning(market, t.auction).map("WARNING: " + _) ++ Seq(
      s"fees committed: mint ${Fmt.erg(t.mintFee)}, pull ${Fmt.erg(t.pullFee)}",
      "Output 0 is the request; any batcher can mint it with `mint-shares <its box id>`."))
  }

  /**
   * The warning zcs1 requires before a bond of a market without an oracle is split into Selective or Dutch shares.
   * Its own auction already offers the collateral down to 105% of the repayment, so the vault's may sell it for less
   * than it is worth. The words are the same for both vaults and in every client.
   */
  private[standard] def sharesWarning(m: Market, auction: Option[AuctionTerms]): Option[String] =
    if (m.hasOracle || auction.isEmpty) None else Some("Auctions on token loans may not clear effectively")

  /** The Dutch mint's own bounds on auction terms, checked before a request commits to them. */
  private[standard] def checkAuction(a: AuctionTerms): Unit = {
    if (a.floorBps < 0L || a.floorBps > a.openingBps || a.openingBps > 1000000L) fail("the auction needs 0 <= floor <= opening <= 10000%")
    if (a.length < 1L || a.length > 1000000L) fail("the auction length must be 1 to 1000000 blocks")
    if (a.expiry < a.length || a.expiry > 1000000L) fail("the auction expiry must be from its length to 1000000 blocks")
    if (a.threshold < SelectiveThreshold) fail(s"the in-kind threshold must be at least $SelectiveThreshold raw units")
  }

  /**
   * How a share token's metadata departs from zcs1, read from the request that minted it: its R9 must be
   * the template with or without its bond, its count 100,000,000, and its issuing box (the mint's OUTPUTS(0))
   * must leave R7 to R9 empty. Empty when it matches.
   */
  def shareMetadataIssues(shareId: ErgoId): Seq[String] = {
    val request = nodeApi.boxById(shareId.toString).flatMap(j => Try(NodeJson.box(j)).toOption).flatMap(protocol.asShareRequest)
    request.fold(Seq("cannot read the request that minted it")) { req =>
      val issuing = nodeApi.boxById(shareId.toString).flatMap(NodeJson.spentBy).flatMap(nodeApi.transactionById)
        .flatMap(_.hcursor.downField("outputs").focus.flatMap(_.asArray).flatMap(_.headOption))
        .flatMap(j => Try(NodeJson.box(j)).toOption)
      requestMetadataIssues(req) ++ issuing.filter(_.registers.size > 3)
        .map(_ => "its issuing box sets R7 to R9, which zcs1 leaves empty")
    }
  }

  /** How a share request's committed count and metadata depart from zcs1. Empty when they match. */
  def requestMetadataIssues(req: StdShareRequest): Seq[String] = {
    val market = req.dutch.orElse(assetMarket(req.bondAsset))
    val auction = req.dutch.flatMap(_ => AuctionTerms.fromLongs(req.auction))
    val count = if (req.shares != StandardMetadata.ShareCount)
      Seq(s"its share count is ${req.shares}, not zcs1's ${StandardMetadata.ShareCount}") else Seq.empty
    count ++ market.fold(Seq("its bond asset was not minted by a standard order")) { m =>
      val generic = StandardMetadata.shares(m, auction, None)
      val facts = bondFacts(req.bondAsset)
      val standard = facts.map(f => StandardMetadata.shares(m, auction, Some(f))).getOrElse(generic)
      val allowed = Seq(standard, generic, StandardMetadata.oldShares(m, auction, None)) ++ facts.map(f => StandardMetadata.oldShares(m, auction, Some(f)))
      val found = req.metadata.map(StandardMetadata.text)
      if (allowed.contains(found)) Seq.empty
      else if (allowed.exists(_.headOption == found.headOption) && found.lift(2).contains(StandardMetadata.ShareDecimals))
        Seq(s"its description is '${found.lift(1).getOrElse("").take(60)}', not zcs1's '${standard(1).take(60)}'")
      else Seq(s"its name is '${found.headOption.getOrElse("")}', not zcs1's '${standard.head}'" +
        (if (found.lift(2).exists(_ != StandardMetadata.ShareDecimals))
          s" (and ${found(2)} decimals, not ${StandardMetadata.ShareDecimals})" else ""))
    }
  }

  /** Mint a request's shares: N to its owner, N+1 locked in the vault with the bond unit. Earns the mint fee. */
  def mintShares(requestId: String): Prepared = {
    val req = protocol.asShareRequest(unspent(requestId)).getOrElse(fail(s"$requestId is not a share mint request"))
    if (req.shares < 1L || req.shares > 1000000000L || req.pullFee < MinBatchingFee || req.mintFee < MinBatchingFee ||
      req.pullFee > req.box.value || req.mintFee > req.box.value - req.pullFee)
      fail("the request's terms are outside its contract's bounds, so only its owner can cancel it")
    val owner = ownerTree(req.ownerHash, req.box, "share owner")
    val shareId = req.shareId
    val shares = UTXO(Contract(owner), MinBox, Seq(Token(shareId, req.shares)), req.metadata.map(bytesValue))
    val vaultValue = req.box.value - req.mintFee - MinBox
    val fixedRegs = Seq(bytesValue(req.bondAsset.getBytes), longsValue(req.shares, req.shares, req.pullFee))
    val (vault, input, data) = req.dutch match {
      case None =>
        (UTXO(protocol.contracts.fractionalVault, vaultValue, Seq(Token(shareId, req.shares + 1L), Token(req.bondAsset, 1L)),
          fixedRegs), req.box, Seq.empty[InputUTXO])
      case Some(m) =>
        val (state, repayment, settledBond) = bondState(req.bondAsset)
        val regs = fixedRegs ++ Seq(ErgoValue.of(0.toByte), longsValue(repayment +: req.auction :+ 0L: _*), bytesValue(m.tokenBytes))
        val in = settledBond.foldLeft(req.box.withCtxVar(0.toByte, intValue(0)))((b, bytes) => b.withCtxVar(1.toByte, bytesValue(bytes)))
        (UTXO(protocol.contracts.dutchVault, vaultValue, Seq(Token(shareId, req.shares + 1L), Token(req.bondAsset, 1L)), regs),
          in, Seq(state))
    }
    prepare(s"Mint shares from $requestId", plan(Seq(input), Seq(shares, vault), minted = Some(shareId), dataInputs = data),
      Seq(s"${req.shares} shares $shareId to the owner; ${req.shares + 1} locked in the vault with bond unit ${req.bondAsset}",
        s"you keep the ${Fmt.erg(req.mintFee)} mint fee, less the miner fee"))
  }

  def cancelShareRequest(requestId: String): Prepared = {
    val req = protocol.asShareRequest(unspent(requestId)).getOrElse(fail(s"$requestId is not a share mint request"))
    prepare(s"Cancel share request $requestId", sweep(Seq(req.box, walletBoxAt(req.ownerHash, "owner"))))
  }

  // ═══ PULL, SALE ═══════════════════════════════════════════════════════════

  /**
   * Pull a settled bond's vault into the share vault holding its unit; all 3 bond units burn. A liquidated
   * bond's lot opens an auction when some lot item is under the vault's in-kind threshold: the floor auction
   * (state 1) if the vault holds less currency than the floor, else an excess auction (state 4) if the opening
   * is above zero. Earns the pull fee.
   */
  def pull(vaultId: String): Prepared = {
    val v = protocol.asShareVault(unspent(vaultId)).getOrElse(fail(s"$vaultId is not a share vault"))
    if (!v.holding) fail("the vault has already pulled its bond's settlement")
    val source = settlementsOf(v.bondAsset).headOption
      .getOrElse(fail(s"bond ${v.bondAsset} has not been repaid or liquidated yet"))
    if (v.pullFee < 0L || v.pullFee > v.box.value) fail("the vault's pull fee is out of bounds")
    val value = addAmount(v.box.value, source.box.value) - v.pullFee
    val tokens = Token(v.shareId, v.n + 1L) +: source.proceeds
    val supply = Seq(bytesValue(v.bondAsset.getBytes), longsValue(v.n, v.outstanding, v.pullFee))
    val (regs, note) =
      if (!v.dutch) (supply :+ ErgoValue.of((if (source.liquidated) 1 else 0).toByte),
        if (source.liquidated) "liquidated: holders are paid in kind" else "repaid")
      else {
        val currency = v.currencyToken
        val held = currency.fold(value)(id => source.proceeds.filter(_.id == id).map(_.amount).sum)
        val lotTokens = source.proceeds.filterNot(t => currency.contains(t.id))
        val lotErg = if (currency.isEmpty) 0L else value - MinBox
        // ERG beside a settlement in the currency alone is sold only above 0.01 ERG, as the vault has it.
        val hasLot = lotTokens.nonEmpty || (currency.isDefined && source.box.value > SpareLotErg)
        val short = BigInt(held) * 10000 < BigInt(v.auction(0)) * v.auction(2)
        val thin = lotTokens.exists(_.amount < v.threshold) || (currency.isDefined && lotErg < v.threshold)
        val sells = source.liquidated && hasLot && thin
        val state: Byte =
          if (!source.liquidated) 0 else if (sells && short) 1 else if (sells && v.auction(1) > 0L) 4 else 2
        val began = if (state == 1 || state == 4) height.toLong else 0L
        (supply ++ Seq(ErgoValue.of(state), longsValue(v.auction.updated(6, began): _*), bytesValue(v.currency.get)),
          state match {
            case 0 => "repaid"
            case 1 => s"liquidated: a Dutch auction of the lot opens at height $began; holders may take it in kind " +
              s"from height ${began + v.auctionExpiry} if it is unsold"
            case 4 => s"liquidated with the floor already held: an excess auction of the thin lot opens at height $began, " +
              s"falling to nothing by height ${began + v.auctionLength}, after which holders take it in kind"
            case _ if !hasLot => "liquidated: there is no lot to sell; holders are paid in kind"
            case _ if !thin => s"liquidated: every lot item holds at least ${v.threshold} raw units, so it splits pro rata; " +
              "holders are paid in kind (`sell-lot` auctions what you claim)"
            case _ => "liquidated: the auction's opening is 0, so nothing is auctioned; holders are paid in kind"
          })
      }
    val nextBase = UTXO(Contract(v.box.input.getErgoTree), math.max(value, MinBox), tokens, regs)
    val nextSize = boxSize(nextBase)
    if (nextSize > MaxBoxSize)
      fail(s"the pulled share vault would be $nextSize bytes, above Ergo's $MaxBoxSize-byte box limit " +
        "(reassemble all shares for a final claim to take the bond unit and claim the bond vault directly)")
    val next = nextBase.setValue(math.max(value, minBoxValue(nextBase)))
    prepare(s"Pull bond ${v.bondAsset} into $vaultId",
      plan(Seq(v.box.withCtxVar(0.toByte, intValue(0)), source.box), Seq(next), burn = Seq(Token(v.bondAsset, 3L))),
      Seq(note, s"you keep the ${Fmt.erg(v.pullFee)} pull fee, less the miner fee"))
  }

  /** The least currency a Dutch vault must hold after a sale at `at`, in its currency's raw units. */
  def lotTarget(v: StdShareVault, at: Long): Long = {
    val Seq(repayment, opening, floor, length, _, _, began) = v.auction
    if (length < 1L) fail("the auction has no length")
    val since = math.min(math.max(at - began, 0L), length)
    val num = BigInt(repayment) * (BigInt(opening) * length - BigInt(opening - floor) * since)
    val den = BigInt(10000) * length
    val target = (num + den - 1) / den
    if (!target.isValidLong) fail("the auction target exceeds the supported amount range")
    target.toLong
  }

  /** What a Dutch vault holds of its currency now. */
  def currencyHeld(v: StdShareVault): Long =
    v.currencyToken.fold(v.box.value)(id => v.assets.filter(_.id == id).map(_.amount).sum)

  /**
   * What an excess auction's buyer adds at `at`: repayment * opening * (length - since) / (10000 * length), rounded
   * up. None once the fall has ended: the price is zero and the lot goes in kind.
   */
  def excessPrice(v: StdShareVault, at: Long): Option[Long] = {
    val Seq(repayment, opening, _, length, _, _, began) = v.auction
    val since = math.max(at - began, 0L)
    if (since >= length) None
    else {
      val num = BigInt(repayment) * opening * (length - since)
      val den = BigInt(10000) * length
      val price = (num + den - 1) / den
      if (!price.isValidLong) fail("the excess auction price exceeds the supported amount range")
      Some(price.toLong)
    }
  }

  /**
   * Buy a Dutch auction's lot and take everything that is not the currency. A floor auction: bring the vault's
   * currency up to the current target. An excess auction: add its current price. Both fall with height, so a
   * purchase priced now stays valid later, except that an excess auction ends when its price reaches zero.
   */
  def buyLot(boxId: String): Prepared = {
    val box = unspent(boxId)
    protocol.asBond(box).map(buyCollateral).getOrElse(
      buyVaultLot(protocol.asShareVault(box).getOrElse(fail(s"$boxId is neither a share vault nor a bond"))))
  }

  private def buyVaultLot(v: StdShareVault): Prepared = {
    val vaultId = v.box.id.toString
    if (!v.auctionOpen) fail("the vault has no open auction")
    if (v.auction(3) < 1L) fail("the auction has no length")
    val before = currencyHeld(v)
    // An excess sale must land strictly before the end of the fall; both auctions fall with height, so pricing at the
    // current height stays valid at later heights before the auction ends.
    val after = if (v.excess) {
      val price = excessPrice(v, height.toLong).getOrElse(fail(s"the excess auction's price reached zero at height " +
        s"${v.auctionStart + v.auctionLength}: holders now claim the lot in kind"))
      if (height.toLong + 1L >= v.auctionStart + v.auctionLength)
        fail("the excess auction ends at the next block, so a purchase could not land in time")
      addAmount(before, price)
    } else math.max(lotTarget(v, height.toLong), before)
    val m = Market.of(v.currencyToken).getOrElse(fail("the vault's currency is not a market this client knows"))
    // Keep only the five protocol registers (R4-R8), stripping any unknown trailing R9.
    val regs = v.box.registers.take(5).updated(2, ErgoValue.of(2.toByte))
    // A floor auction sells the whole lot. An excess auction sells only the items under the in-kind threshold; the
    // contract keeps the rest in the vault, after the reserve and any token currency, for pro rata claims.
    val kept = v.keptBySale
    val sold = v.currencyToken match {
      case None =>
        val base = UTXO(Contract(v.box.input.getErgoTree), math.max(after, MinBox), v.box.tokens.head +: kept, regs)
        base.setValue(math.max(after, minBoxValue(base)))
      case Some(id) =>
        val base = UTXO(Contract(v.box.input.getErgoTree), MinBox, Seq(v.box.tokens.head, Token(id, after)) ++ kept, regs)
        val minErg = minBoxValue(base)
        base.setValue(if (v.saleKeepsErg) math.max(v.box.value, minErg) else minErg)
    }
    val lot = v.currencyToken.fold(v.assets)(id => v.assets.filterNot(_.id == id)).filterNot(kept.contains)
    val lotErg = if (v.currencyToken.isEmpty || v.saleKeepsErg) 0L else math.max(0L, v.box.value - sold.value)
    prepare(s"Buy the lot of $vaultId", plan(Seq(v.box.withCtxVar(0.toByte, intValue(0))), Seq(sold)),
      Seq(s"pay ${Units.amount(after - before, m)} into the vault (it then holds ${Units.amount(after, m)})",
        s"receive the lot: ${Fmt.contents(lotErg, lot)}") ++
        (if (kept.isEmpty && !v.saleKeepsErg) Seq.empty
         else Seq(s"stays in the vault for pro rata claims: ${Fmt.contents(if (v.saleKeepsErg) v.box.value - MinBox else 0L, kept)}")))
  }

  // ═══ CLAIMS ═══════════════════════════════════════════════════════════════

  /**
   * Claim with shares this wallet holds. Holding every outstanding share is a final claim: the vault and its
   * reserve go too, before the pull taking the bond unit itself. Otherwise a partial claim pays the burned
   * fraction of each asset, rounded down, and waits for a Dutch auction's expiry.
   */
  def claimShares(shareId: String, amount: Option[Long]): Prepared = {
    val id = Try(ErgoId.create(shareId)).getOrElse(fail(s"$shareId is not a token id"))
    val v = shareVault(id).getOrElse(fail(s"no share vault holds the reserve of $shareId"))
    val boxes = walletBoxes.filter(_.tokens.exists(_.id == id))
    val held = boxes.flatMap(_.tokens).filter(_.id == id).map(_.amount).sum
    if (held == 0L) fail(s"this wallet holds no $shareId")
    val tag = Seq(bytesValue(v.box.id.getBytes))
    if (held >= v.outstanding && amount.forall(_ >= v.outstanding)) {
      val payoutBase = UTXO(Contract(myTree), math.max(v.box.value, MinBox), v.assets, tag)
      val payout = payoutBase.setValue(math.max(v.box.value, minBoxValue(payoutBase)))
      prepare(s"Final claim on $shareId", plan(v.box.withCtxVar(1.toByte, intValue(0)) +: boxes, Seq(payout),
        burn = Seq(Token(id, v.outstanding + v.n + 1L))),
        Seq(s"burns all ${v.outstanding} outstanding shares and the vault's reserve; takes " +
          Fmt.contents(v.box.value, v.assets) + (if (v.holding) " (the bond unit itself: the bond is not settled yet)" else "")))
    } else {
      val burned = amount.getOrElse(held)
      if (burned < 1L || burned > held) fail(s"claim 1 to $held shares")
      if (burned >= v.outstanding) fail(s"$burned is every outstanding share: that is a final claim, which needs them all")
      if (v.holding) fail("the bond has not settled into the vault yet: pull it first, or make a final claim with every share")
      if (v.auctionOpen && height.toLong < v.claimableFrom)
        fail(if (v.excess) s"the excess auction runs until height ${v.claimableFrom}, when its price reaches zero; claims wait for it"
          else s"the auction holds until its expiry at height ${v.claimableFrom}; claims wait for it")
      def part(n: Long): Long = (BigInt(n) * burned / v.outstanding).toLong
      val paidErg = part(v.box.value)
      // A token's part can round to zero, and a token box cannot hold zero of one: drop it before building.
      val paid = v.assets.flatMap(t => Some(part(t.amount)).filter(_ > 0L).map(Token(t.id, _)))
      val kept = v.assets.flatMap(t => Some(t.amount - part(t.amount)).filter(_ > 0L).map(Token(t.id, _)))
      val state = if (v.auctionOpen) Some(3.toByte) else v.state
      // Keep only the protocol registers (R4-R8 for Dutch, R4-R6 for plain), stripping unknown trailing registers.
      val baseRegs = v.box.registers.take(if (v.dutch) 5 else 3)
      val regs = baseRegs.updated(1, longsValue(v.n, v.outstanding - burned, v.pullFee))
        .patch(2, state.map(s => ErgoValue.of(s)).toSeq, if (baseRegs.size > 2) 1 else 0)
      val nextBase = UTXO(Contract(v.box.input.getErgoTree), math.max(v.box.value - paidErg, MinBox),
        Token(id, v.n + 1L) +: kept, regs)
      val next = nextBase.setValue(math.max(v.box.value - paidErg, minBoxValue(nextBase)))
      val payoutBase = UTXO(Contract(myTree), math.max(paidErg, MinBox), paid, tag)
      val payout = payoutBase.setValue(math.max(paidErg, minBoxValue(payoutBase)))
      // zcs1: warn when a holding rounds to nothing; it stays in the vault for later claimants.
      val rounded = v.assets.filter(t => part(t.amount) == 0L).map { t =>
        s"WARNING: this claim takes none of ${t.id} (${t.amount} held); claim at least " +
          s"${(BigInt(v.outstanding) + t.amount - 1) / t.amount} shares to receive some"
      }
      prepare(s"Claim $burned of $shareId",
        plan(v.box.withCtxVar(0.toByte, intValue(1)).withCtxVar(1.toByte, intValue(0)) +: boxes, Seq(payout, next),
          burn = Seq(Token(id, burned))),
        Seq(s"burns $burned of ${v.outstanding} outstanding shares; takes ${Fmt.contents(paidErg, paid)}" +
          (if (v.auctionOpen) "; this closes the unsold auction, so holders take the lot in kind" else "")) ++ rounded)
    }
  }
}
