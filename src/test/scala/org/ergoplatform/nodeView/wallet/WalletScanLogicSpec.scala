package org.ergoplatform.nodeView.wallet

import org.ergoplatform.utils.{ErgoCorePropertyTest, WalletTestOps}
import WalletScanLogic.{extractWalletOutputs, scanBlockTransactions}
import org.ergoplatform.db.DBSpec
import org.ergoplatform.modifiers.mempool.ErgoTransaction
import org.ergoplatform.nodeView.wallet.persistence.{OffChainRegistry, WalletRegistry, WalletStorage}
import org.ergoplatform.nodeView.wallet.scanning.{EqualsScanningPredicate, ScanRequest, ScanSerializer, ScanWalletInteraction}
import org.ergoplatform.wallet.Constants
import org.ergoplatform.wallet.Constants.ScanId
import org.ergoplatform.{ErgoBox, ErgoBoxCandidate, Input}
import org.scalacheck.Gen
import org.iq80.leveldb.Options
import scorex.db.{LDBFactory, LDBKVStore}
import sigma.Colls
import sigma.ast.{ByteArrayConstant, ErgoTree, IntConstant, LongConstant}
import org.ergoplatform.settings.Constants.{FalseTree, TrueTree}

import scala.util.Random

class WalletScanLogicSpec extends ErgoCorePropertyTest with DBSpec with WalletTestOps {
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.wallet.utils.WalletGenerators._

  private case class TrackedTransaction(tx: ErgoTransaction,
                                        payments: List[ErgoTree],
                                        paymentValues: List[Int],
                                        appPayments: List[ErgoTree],
                                        appPaymentValues: List[Int],
                                        miningRewards: List[ErgoTree],
                                        miningRewardValues: List[Int]) {
    def scriptsCount: Int = payments.size + appPayments.size + miningRewards.size

    def valuesSum: Long = (paymentValues ++ appPaymentValues ++ miningRewardValues).sum
  }

  private val prover = defaultProver
  private val monetarySettings = initSettings.chainSettings.monetary.copy(minerRewardDelay = 720)
  private val s = initSettings.copy(chainSettings = initSettings.chainSettings.copy(monetary = monetarySettings))

  private val scanningPredicate = EqualsScanningPredicate(ErgoBox.ScriptRegId, ByteArrayConstant(TrueTree.bytes))
  private val appReq = ScanRequest("True detector", scanningPredicate, Some(ScanWalletInteraction.Off), None)
  private val scanId: ScanId = ScanId @@ 50.toShort

  private val pubkeys = prover.hdPubKeys
  private val miningScripts = WalletCache.miningScripts(pubkeys, s)

  private def paymentsGen: Gen[List[ErgoTree]] = Gen.listOf(Gen.oneOf(pubkeys.map(ek => ErgoTree.fromSigmaBoolean(ek.key))))

  private def miningRewardsGen: Gen[List[ErgoTree]] = Gen.listOf(Gen.oneOf(miningScripts))

  private def nonTrackablePaymentsGen: Gen[List[ErgoTree]] = Gen.nonEmptyListOf(Gen.const(FalseTree))

  private def appPaymentsGen: Gen[List[ErgoTree]] = Gen.listOf(Gen.const(TrueTree))

  private def walletVarsGen: Gen[WalletVars] = {
    for {
      // To check that scanning works with locked wallet, we randomly choose whether the prover is set or not
      proverSet <- Gen.oneOf(true, false)
    } yield {
      if (proverSet) {
        WalletVars(Some(prover), Seq(appReq.toScan(scanId).get), None)(s)
      } else {
        val cache = WalletCache(pubkeys, s)
        WalletVars(None, Seq(appReq.toScan(scanId).get), Some(cache))(s)
      }
    }
  }

  private def trackedTransactionGen: Gen[TrackedTransaction] = {
    for {
      payments <- paymentsGen
      appPayments <- appPaymentsGen
      miningRewards <- miningRewardsGen
      nonTrackablePayments <- nonTrackablePaymentsGen
    } yield {
      def valueGen(): Int = Random.nextInt(1000) + 100

      val appPaymentValues = appPayments.map(_ => valueGen())
      val paymentValues = payments.map(_ => valueGen())
      val miningRewardValues = miningRewards.map(_ => valueGen())
      val nonTrackableValues = nonTrackablePayments.map(_ => valueGen())
      val outs = (payments ++ appPayments ++ miningRewards ++ nonTrackablePayments)
        .zip(paymentValues ++ appPaymentValues ++ miningRewardValues ++ nonTrackableValues)
        .map { case (script, vl) => new ErgoBoxCandidate(vl, script, creationHeight = 1) }
        .toIndexedSeq

      val tx = new ErgoTransaction(fakeInputs, IndexedSeq.empty, outs)

      TrackedTransaction(tx, payments, paymentValues, appPayments, appPaymentValues, miningRewards, miningRewardValues)
    }
  }

  property("extractWalletOutputs properly extracts") {
    val height = Random.nextInt(200) - 100
    val inclusionHeightOpt = if (height <= 0) None else Some(height)

    forAll(trackedTransactionGen, walletVarsGen) { case (trackedTransaction, walletVars) =>
      val foundBoxes = extractWalletOutputs(trackedTransaction.tx, inclusionHeightOpt, walletVars, None)
      foundBoxes.length shouldBe trackedTransaction.scriptsCount
      foundBoxes.map(_.inclusionHeightOpt).forall(_ == inclusionHeightOpt) shouldBe true
      foundBoxes.map(_.value).sum shouldBe trackedTransaction.valuesSum
      foundBoxes.forall(tb => if (trackedTransaction.payments.contains(tb.box.ergoTree)) {
        tb.scans == Set(Constants.PaymentsScanId)
      } else if (trackedTransaction.miningRewards.contains(tb.box.ergoTree)) {
        tb.scans == Set(Constants.MiningScanId)
      } else {
        tb.scans == Set(scanId)
      }) shouldBe true
    }
  }

  property("extractWalletOutputs filters out boxes with dust") {
    val height = Random.nextInt(200) - 100
    val inclusionHeightOpt = if (height <= 0) None else Some(height)
    forAll(trackedTransactionGen, walletVarsGen) { case (trackedTransaction, walletVars) =>
      val highDustLimit = Some(Long.MaxValue)
      val foundBoxes1 = extractWalletOutputs(trackedTransaction.tx, inclusionHeightOpt, walletVars, highDustLimit)
      foundBoxes1 shouldBe empty
      val lowDustLimit = Some(1L)
      val foundBoxes2 = extractWalletOutputs(trackedTransaction.tx, inclusionHeightOpt, walletVars, lowDustLimit)
      foundBoxes2.forall(_.value > 1) shouldBe true
    }
  }

  property("scanBlockTransactions") {
    withVersionedStore(10) { store =>
      val walletVars = walletVarsGen.sample.get
      val emptyReg = new WalletRegistry(store)(settings.walletSettings)
      val emptyOff = OffChainRegistry.empty
      val blockId = modIdGen.sample.get

      val height0 = 5
      //simplest case - we're scanning an empty block
      val (r0, o0, f0) =
        scanBlockTransactions(emptyReg, emptyOff, walletVars, height0, blockId,
                              Seq.empty, None, None, WalletProfile.User).get
      val r0digest = r0.fetchDigest()
      r0digest.walletBalance shouldBe 0
      r0digest.walletAssetBalances.size shouldBe 0
      r0digest.height shouldBe height0

      val o0digest = o0.digest
      o0digest.walletBalance shouldBe 0
      o0digest.walletAssetBalances.size shouldBe 0
      o0digest.height shouldBe height0

      var registry = r0
      var off = o0

      forAll(trackedTransactionGen) { trackedTransaction =>
        //applying one transaction creating boxes
        val creatingTx = trackedTransaction.tx
        val txs = Seq(creatingTx)
        val height1 = 5

        val regDigestBefore = registry.fetchDigest().walletBalance
        val offDigestBefore = off.digest.walletBalance

        val (r1, o1, f1) =
          scanBlockTransactions(registry, off, walletVars, height1, blockId,
                                txs, Some(f0), None, WalletProfile.User).get
        val r1digest = r1.fetchDigest()
        r1digest.walletBalance shouldBe (regDigestBefore + trackedTransaction.paymentValues.sum)
        r1digest.walletAssetBalances.size shouldBe 0
        r1digest.height shouldBe height1

        val o1digest = o1.digest
        o1digest.walletBalance shouldBe (offDigestBefore + trackedTransaction.paymentValues.sum)
        o1digest.walletAssetBalances.size shouldBe 0
        o1digest.height shouldBe height1

        registry = r1
        off = o1

        //applying a transaction spending outputs of previous transaction and creating new one with the same outputs
        val tx = trackedTransaction.tx
        val inputs = tx.outputs.map(_.id).map(id => Input(id, emptyProverResult))
        val spendingTx = ErgoTransaction(inputs, IndexedSeq.empty, tx.outputCandidates)

        val (r2, o2, f2) =
          scanBlockTransactions(registry, off, walletVars, height1 + 1, blockId,
                                Seq(spendingTx), Some(f1), None, WalletProfile.User).get

        val r2digest = r2.fetchDigest()
        r2digest.walletBalance shouldBe (regDigestBefore + trackedTransaction.paymentValues.sum)
        r2digest.walletAssetBalances.size shouldBe 0
        r2digest.height shouldBe height1 + 1

        val o2digest = o2.digest
        o2digest.walletBalance shouldBe (offDigestBefore + trackedTransaction.paymentValues.sum)
        o2digest.walletAssetBalances.size shouldBe 0
        o2digest.height shouldBe height1 + 1

        registry = r2
        off = o2

        //applying a transaction spending outputs of the previous transaction
        val inputs2 = spendingTx.outputs.map(_.id).map(id => Input(id, emptyProverResult))
        val outputs2 = IndexedSeq(new ErgoBoxCandidate(spendingTx.outputs.map(_.value).sum, FalseTree, height1))
        val spendingTx2 = new ErgoTransaction(inputs2, IndexedSeq.empty, outputs2)

        val (r3, o3, f3) =
          scanBlockTransactions(registry, off, walletVars, height1 + 2, blockId,
                                Seq(spendingTx2), Some(f2), None, WalletProfile.User).get

        val r3digest = r3.fetchDigest()
        r3digest.walletBalance shouldBe regDigestBefore
        r3digest.walletAssetBalances.size shouldBe 0
        r3digest.height shouldBe height1 + 2

        val o3digest = o3.digest
        o3digest.walletBalance shouldBe offDigestBefore
        o3digest.walletAssetBalances.size shouldBe 0
        o3digest.height shouldBe height1 + 2

        registry = r3
        off = o3

        //applying all the three previous transactions
        val threeTxs = Seq(creatingTx, spendingTx, spendingTx2)

        val (r4, o4, _) =
          scanBlockTransactions(registry, off, walletVars, height1 + 3, blockId,
                                threeTxs, Some(f3), None, WalletProfile.User).get

        val r4digest = r4.fetchDigest()
        r4digest.walletBalance shouldBe regDigestBefore
        r4digest.walletAssetBalances.size shouldBe 0
        r4digest.height shouldBe height1 + 3
        r4.walletUnspentBoxes() shouldBe Seq.empty

        val o4digest = o4.digest
        o4digest.walletBalance shouldBe offDigestBefore
        o4digest.walletAssetBalances.size shouldBe 0
        o4digest.height shouldBe height1 + 3

        registry = r4
        off = o4
      }
    }
  }

  property("external scan prioritized over payments one if walletInteraction = off, otherwise shared") {
    val intFlagGen = Gen.oneOf(ScanWalletInteraction.Off, ScanWalletInteraction.Shared, ScanWalletInteraction.Forced)
    forAll(intFlagGen) { intFlag =>
      val pk = ErgoTree.fromSigmaBoolean(pubkeys.head.key)
      val outs = IndexedSeq(new ErgoBoxCandidate(1000, pk, creationHeight = 1))
      val tx = new ErgoTransaction(fakeInputs, IndexedSeq.empty, outs)

      val cache = WalletCache(pubkeys, s)
      val paymentPredicate = EqualsScanningPredicate(ErgoBox.ScriptRegId, ByteArrayConstant(pk.bytes))
      val paymentScanReq = ScanRequest("Payment scan", paymentPredicate, Some(intFlag), Some(true))
      val walletVars = WalletVars(None, Seq(paymentScanReq.toScan(scanId).get), Some(cache))(s)

      val boxes = extractWalletOutputs(tx, Some(1), walletVars, None)

      if (intFlag == ScanWalletInteraction.Shared || intFlag == ScanWalletInteraction.Forced) {
        boxes.size shouldBe 1
        boxes.head.scans.size shouldBe 2
        boxes.head.scans shouldBe Set(scanId, Constants.PaymentsScanId)
      } else {
        boxes.size shouldBe 1
        boxes.head.scans.size shouldBe 1
        boxes.head.scans.head shouldBe scanId
      }
    }
  }

  property("scan with forced flag is sharing boxes with the p2k-wallet") {
    val outs = IndexedSeq(new ErgoBoxCandidate(1000, TrueTree, creationHeight = 1))
    val tx = new ErgoTransaction(fakeInputs, IndexedSeq.empty, outs)

    val cache = WalletCache(pubkeys, s)
    val paymentPredicate = EqualsScanningPredicate(ErgoBox.ScriptRegId, ByteArrayConstant(TrueTree.bytes))
    val paymentScanReq = ScanRequest("Payment scan", paymentPredicate, Some(ScanWalletInteraction.Forced), Some(false))
    val walletVars = WalletVars(None, Seq(paymentScanReq.toScan(scanId).get), Some(cache))(s)

    val boxes = extractWalletOutputs(tx, Some(1), walletVars, None)

    boxes.size shouldBe 1
    boxes.head.scans.size shouldBe 2
    boxes.head.scans shouldBe Set(scanId, Constants.PaymentsScanId)
  }

  property("scan with forced flag adds PaymentsScanId even when scriptsFilter matches without a wallet payment script") {
    val outs = IndexedSeq(new ErgoBoxCandidate(1000, TrueTree, creationHeight = 1))
    val tx = new ErgoTransaction(fakeInputs, IndexedSeq.empty, outs)

    // Deterministically simulate a scriptsFilter Bloom false positive for TrueTree (not in trackedBytes)
    val fpCache = WalletCache(pubkeys, s)
    fpCache.scriptsFilter.put(TrueTree.bytes)
    fpCache.scriptsFilter.mightContain(TrueTree.bytes) shouldBe true
    fpCache.trackedBytes.exists(_.sameElements(TrueTree.bytes)) shouldBe false

    val truePredicate = EqualsScanningPredicate(ErgoBox.ScriptRegId, ByteArrayConstant(TrueTree.bytes))
    val forcedScan = ScanRequest("Forced scan", truePredicate, Some(ScanWalletInteraction.Forced), Some(false))
      .toScan(scanId).get
    val forcedWalletVars = WalletVars(None, Seq(forcedScan), Some(fpCache))(s)

    val forcedBoxes = extractWalletOutputs(tx, Some(1), forcedWalletVars, None)
    forcedBoxes.size shouldBe 1
    forcedBoxes.head.scans shouldBe Set(scanId, Constants.PaymentsScanId)

    // Control: Shared scan under the same scriptsFilter false positive must not spuriously add PaymentsScanId
    val sharedScan = ScanRequest("Shared scan", truePredicate, Some(ScanWalletInteraction.Shared), Some(false))
      .toScan(scanId).get
    val sharedWalletVars = WalletVars(None, Seq(sharedScan), Some(fpCache))(s)

    val sharedBoxes = extractWalletOutputs(tx, Some(1), sharedWalletVars, None)
    sharedBoxes.size shouldBe 1
    sharedBoxes.head.scans shouldBe Set(scanId)

    // Mining script is also in scriptsFilter while paymentsTriggered is false
    val miningScript = miningScripts.head
    val miningTx = new ErgoTransaction(
      fakeInputs,
      IndexedSeq.empty,
      IndexedSeq(new ErgoBoxCandidate(1000, miningScript, creationHeight = 1))
    )
    val miningPredicate = EqualsScanningPredicate(ErgoBox.ScriptRegId, ByteArrayConstant(miningScript.bytes))
    val forcedMiningScan = ScanRequest("Forced mining scan", miningPredicate, Some(ScanWalletInteraction.Forced), Some(false))
      .toScan(scanId).get
    val miningWalletVars = WalletVars(None, Seq(forcedMiningScan), Some(WalletCache(pubkeys, s)))(s)

    val miningBoxes = extractWalletOutputs(miningTx, Some(1), miningWalletVars, None)
    miningBoxes.size shouldBe 1
    miningBoxes.head.scans shouldBe Set(scanId, Constants.MiningScanId, Constants.PaymentsScanId)
  }

  property("scanBlockTransactions does not persist WalletTransaction on outputsFilter Bloom false positive") {
    withVersionedStore(10) { store =>
      val cache = WalletCache(pubkeys, s)
      val walletVars = WalletVars(None, Seq.empty, Some(cache))(s)
      val registry = new WalletRegistry(store)(settings.walletSettings)
      val offChain = OffChainRegistry.empty
      val blockId = modIdGen.sample.get

      val unrelatedInput = fakeInputs.head
      val unrelatedTx = new ErgoTransaction(
        IndexedSeq(unrelatedInput),
        IndexedSeq.empty,
        IndexedSeq(new ErgoBoxCandidate(1000, FalseTree, creationHeight = 1))
      )

      // Seed outputsFilter with the unrelated input's boxId to deterministically trigger a Bloom false positive
      val outputsFilter = WalletCache.emptyFilter(WalletProfile.User.outputsFilterSize)
      outputsFilter.put(unrelatedInput.boxId)
      outputsFilter.mightContain(unrelatedInput.boxId) shouldBe true

      val (regAfterFp, _, filterAfterFp) = scanBlockTransactions(
        registry, offChain, walletVars, height = 1, blockId,
        Seq(unrelatedTx), Some(outputsFilter), None, WalletProfile.User
      ).get

      regAfterFp.getTx(unrelatedTx.id) shouldBe None
      regAfterFp.allWalletTxs() shouldBe empty
      regAfterFp.walletUnspentBoxes() shouldBe empty

      // Verify a genuinely related tx alongside another false-positive tx is still persisted cleanly
      val pk = ErgoTree.fromSigmaBoolean(pubkeys.head.key)
      val ownedTx = new ErgoTransaction(
        fakeInputs,
        IndexedSeq.empty,
        IndexedSeq(new ErgoBoxCandidate(2000, pk, creationHeight = 2))
      )
      val blockId2 = modIdGen.sample.get
      val (regAfterMixed, _, _) = scanBlockTransactions(
        regAfterFp, offChain, walletVars, height = 2, blockId2,
        Seq(unrelatedTx, ownedTx), Some(filterAfterFp), None, WalletProfile.User
      ).get

      regAfterMixed.getTx(unrelatedTx.id) shouldBe None
      regAfterMixed.getTx(ownedTx.id).map(_.scanIds.toSet) shouldBe Some(Set(Constants.PaymentsScanId))
      regAfterMixed.allWalletTxs().map(_.id) shouldBe Seq(ownedTx.id)
    }
  }

  property("persisted Long equality scan classifies future outputs after reopen") {
    val directory = createTempDir
    val options = new Options().createIfMissing(true)
    val marker = ByteArrayConstant(Array[Byte](7, 6, 5))
    val longRequest = ScanRequest("Long R4", EqualsScanningPredicate(ErgoBox.R4, LongConstant(42L)),
      Some(ScanWalletInteraction.Off), None)
    val byteRequest = ScanRequest("Byte R4", EqualsScanningPredicate(ErgoBox.R4, marker),
      Some(ScanWalletInteraction.Off), None)

    try {
      val original = new WalletStorage(new LDBKVStore(LDBFactory.factory.open(directory, options)), s)
      val (longScan, byteScan) = try {
        original.addScan(longRequest).get -> original.addScan(byteRequest).get
      } finally original.close()

      val reopened = new WalletStorage(new LDBKVStore(LDBFactory.factory.open(directory, options)), s)
      try {
        val scansById = reopened.allScans.map(scan => scan.scanId -> scan).toMap
        scansById.keySet shouldBe Set(longScan.scanId, byteScan.scanId)
        ScanSerializer.toBytes(scansById(longScan.scanId)).toSeq shouldBe ScanSerializer.toBytes(longScan).toSeq
        ScanSerializer.toBytes(scansById(byteScan.scanId)).toSeq shouldBe ScanSerializer.toBytes(byteScan).toSeq

        val walletVars = WalletVars(reopened, s)
        walletVars.stateCacheOpt shouldBe None
        walletVars.externalScans.map(_.scanId).toSet shouldBe Set(longScan.scanId, byteScan.scanId)

        val outputs = IndexedSeq(
          new ErgoBoxCandidate(1001L, TrueTree, 1, Colls.emptyColl,
            Map(ErgoBox.R4 -> LongConstant(42L))),
          new ErgoBoxCandidate(1002L, TrueTree, 1, Colls.emptyColl,
            Map(ErgoBox.R4 -> IntConstant(42))),
          new ErgoBoxCandidate(1003L, TrueTree, 1, Colls.emptyColl,
            Map(ErgoBox.R4 -> marker))
        )
        val tx = new ErgoTransaction(fakeInputs, IndexedSeq.empty, outputs)
        val found = extractWalletOutputs(tx, Some(1), walletVars, None)

        found.find(_.value == 1003L).map(_.scans) shouldBe Some(Set(byteScan.scanId))
        withClue("PERSISTED_LONG_SCAN_AFTER_REOPEN: ") {
          found.map(_.value).toSet shouldBe Set(1001L, 1003L)
          found.find(_.value == 1001L).map(_.scans) shouldBe Some(Set(longScan.scanId))
        }
      } finally reopened.close()
    } finally deleteRecursive(directory)
  }

}
