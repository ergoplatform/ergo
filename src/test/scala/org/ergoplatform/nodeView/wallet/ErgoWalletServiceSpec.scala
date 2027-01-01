package org.ergoplatform.nodeView.wallet

import java.io.File
import java.nio.file.Files

import org.ergoplatform.ErgoBox.{NonMandatoryRegisterId, R1}
import org.ergoplatform._
import org.ergoplatform.db.DBSpec
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction}
import org.ergoplatform.nodeView.mempool.ErgoMemPoolReader
import org.ergoplatform.nodeView.wallet.ErgoWalletService.{
  ChangeAddressNotOwned,
  WalletLockedForChangeAddress
}
import org.ergoplatform.nodeView.wallet.WalletScanLogic.ScanResults
import org.ergoplatform.nodeView.wallet.persistence.{OffChainRegistry, WalletRegistry, WalletStorage}
import org.ergoplatform.nodeView.wallet.requests.{AssetIssueRequest, BurnTokensRequest, PaymentRequest, TransactionGenerationRequest}
import org.ergoplatform.nodeView.wallet.scanning.{EqualsScanningPredicate, ScanRequest, ScanWalletInteraction}
import org.ergoplatform.sdk.SecretString
import org.ergoplatform.sdk.wallet.TokensMap
import org.ergoplatform.sdk.wallet.secrets.{DerivationPath, ExtendedSecretKey}
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.settings.{ErgoSettings, Parameters}
import org.ergoplatform.utils.fixtures.WalletFixture
import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators.validErgoTransactionGen
import org.ergoplatform.utils.{ErgoCorePropertyTest, MempoolTestHelpers, WalletTestOps}
import org.ergoplatform.wallet.Constants.{PaymentsScanId, ScanId}
import org.ergoplatform.wallet.boxes.BoxSelector.{BoxSelectionError, BoxSelectionResult}
import org.ergoplatform.wallet.boxes.{DefaultBoxSelector, ErgoBoxSerializer, ReemissionData, ReplaceCompactCollectBoxSelector, TrackedBox}
import org.ergoplatform.wallet.crypto.ErgoSignature
import org.ergoplatform.wallet.interpreter.ErgoProvingInterpreter
import org.ergoplatform.wallet.mnemonic.Mnemonic
import org.ergoplatform.wallet.secrets.JsonSecretStorage
import org.scalacheck.Gen
import org.scalatest.BeforeAndAfterAll
import scorex.crypto.hash.Blake2b256
import scorex.db.{LDBKVStore, LDBVersionedStore}
import scorex.util.bytesToId
import scorex.util.encode.Base16
import sigma.Extensions.ArrayOps
import sigma.ast.{ByteArrayConstant, EvaluatedValue, FalseLeaf, SType}
import sigmastate.crypto.DLogProtocol.DLogProverInput
import sigmastate.eval.Extensions._
import sigmastate.helpers.TestingHelpers.testBox

import scala.collection.compat.immutable.ArraySeq
import scala.util.{Random, Success}

class ErgoWalletServiceSpec
  extends ErgoCorePropertyTest
    with MempoolTestHelpers
    with WalletTestOps
    with ErgoWalletSupport
    with DBSpec
    with BeforeAndAfterAll {
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.utils.generators.ErgoNodeWalletGenerators._
  import org.ergoplatform.utils.generators.CoreObjectGenerators._
  import org.ergoplatform.utils.generators.ErgoCoreGenerators._
  import org.ergoplatform.utils.generators.ErgoCoreTransactionGenerators._

  override val ergoSettings: ErgoSettings = settings

  private implicit val x: WalletFixture = new WalletFixture(settings, parameters, getCurrentView(_).vault)
  implicit override val generatorDrivenConfig: PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 4, sizeRange = 4)
  private lazy val pks = getPublicKeys.toList
  private val masterKey = ExtendedSecretKey.deriveMasterKey(Mnemonic.toSeed(SecretString.create("edge talent poet tortoise trumpet dose")), usePre1627KeyDerivation = false)

  override def afterAll(): Unit = try super.afterAll() finally x.stop()

  private def initialState(store: LDBKVStore, versionedStore: LDBVersionedStore, mempool: Option[ErgoMemPoolReader] = None) = {
    ErgoWalletState(
      new WalletStorage(store, settings),
      secretStorageOpt = Option.empty,
      new WalletRegistry(versionedStore)(settings.walletSettings),
      OffChainRegistry.empty,
      outputsFilter = Option.empty,
      WalletVars(Some(defaultProver), Seq.empty, None),
      stateReaderOpt = Option.empty,
      mempoolReaderOpt = mempool,
      utxoStateReaderOpt = Option.empty,
      parameters,
      maxInputsToUse = 1000,
      rescanInProgress = false
    )
  }

  private final class InitializationFixture(val settings: ErgoSettings) {
    val service = new ErgoWalletServiceImpl(settings)
    private var current = ErgoWalletState.initial(settings, parameters).get

    def state: ErgoWalletState = current

    def retain(next: ErgoWalletState): ErgoWalletState = {
      current = next
      next
    }

    def close(): Unit = try current.secretStorageOpt.foreach(_.lock()) finally {
      try current.storage.close() finally current.registry.close()
    }
  }

  // Initialization owns configured paths as well as database handles, so each case gets both roots.
  private def withInitializationFixture(test: InitializationFixture => Unit): Unit = {
    val directory = createTempDir
    val isolated = settings.copy(directory = new File(directory, "node").getPath,
      nodeSettings = settings.nodeSettings.copy(blocksToKeep = -1),
      walletSettings = settings.walletSettings.copy(testMnemonic = None,
        secretStorage = settings.walletSettings.secretStorage.copy(secretDir = new File(directory, "keystore").getPath)))
    val fixture = new InitializationFixture(isolated)
    try test(fixture) finally {
      try fixture.close() finally deleteRecursive(directory)
    }
  }

  property("restoring wallet should fail if pruning is enabled") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletState = initialState(store, versionedStore)
        val walletService = new ErgoWalletServiceImpl(settings)
        val settingsWithPruning = settings.copy(nodeSettings = settings.nodeSettings.copy(blocksToKeep = 0))
        walletService.restoreWallet(
          walletState,
          settingsWithPruning,
          mnemonic = SecretString.create("x"),
          mnemonicPassOpt = None,
          walletPass = SecretString.create("y"),
          usePre1627KeyDerivation = false
        ).failed.get.getMessage shouldBe "Unable to restore wallet when pruning is enabled"
      }
    }
  }

  property("it should prepare unsigned transaction") {
    val inputBoxes = {
      Seq(
        TrackedBox(
          ErgoLikeTransaction(IndexedSeq(), IndexedSeq()),
          creationOutIndex = 0,
          None,
          testBox(1L, TrueTree, 0),
          Set(PaymentsScanId)
        )
      )
    }

    forAll(ergoBoxCandidateGen, ergoBoxCandidateGen, validErgoTransactionGen, proveDlogGen) {
      case (outputCandidate, outputChangeCandidate, (ergoBoxes, _), proveDlog) =>
        val selectionResult = new BoxSelectionResult(inputBoxes, Seq(outputChangeCandidate), None)
        val tx = prepareUnsignedTransaction(Seq(outputCandidate), startHeight, selectionResult, ergoBoxes, Option(proveDlog)).get
        tx.inputs shouldBe inputBoxes.map(_.box.id).map(id => new UnsignedInput(id))
        tx.dataInputs shouldBe ergoBoxes.map(dataInputBox => DataInput(dataInputBox.id))
        tx.outputCandidates.size shouldBe 2
        tx.outputCandidates.map(_.value).sum shouldBe outputCandidate.value + outputChangeCandidate.value

        val txWithChangeBoxesButNoChangeAddress =
          prepareUnsignedTransaction(Seq(outputCandidate), startHeight, selectionResult, ergoBoxes, Option.empty)
        txWithChangeBoxesButNoChangeAddress.isFailure shouldBe true
    }
  }

  property("it should generate valid box candidates from payment request") {
    forAll(validErgoTransactionGen) {
      case (ergoBoxes, _) =>
        val paymentRequest = PaymentRequest(pks.head, 1, Array.empty, Map.empty)
        val paymentCandidates = requestsToBoxCandidates(Seq(paymentRequest), ergoBoxes.head.id, startHeight, parameters, pks).get
        paymentCandidates shouldBe List(new ErgoBoxCandidate(value = 1, ergoTree = pks.head.script, startHeight))
    }
  }

  property("it should generate valid box candidates from asset issue requests") {
    forAll(validErgoTransactionGen) {
      case (ergoBoxes, _) =>
        val ergoBox = ergoBoxes.head

        val registers: Option[Map[NonMandatoryRegisterId, EvaluatedValue[_ <: SType]]] = Option(Map(ErgoBox.R4 -> FalseLeaf))
        val illegalAssetIssueRequest = AssetIssueRequest(address = pks.head, Some(1), amount = 1, "test", "test", 4, registers)
        val invalidCandidates = requestsToBoxCandidates(Seq(illegalAssetIssueRequest), ergoBox.id, startHeight, parameters, pks)
        invalidCandidates.failed.get.getMessage shouldBe "Additional registers contain R0...R6"

        val assetIssueRequestWithoutAddress = AssetIssueRequest(addressOpt = Option.empty, Some(1), amount = 1, "test", "test", 4, Option.empty)
        val missingAddressCandidates = requestsToBoxCandidates(Seq(assetIssueRequestWithoutAddress), ergoBox.id, startHeight, parameters, Seq.empty)
        missingAddressCandidates.failed.get.getMessage shouldBe "No address available for box locking"

        val assetIssueRequestWithoutValue = AssetIssueRequest(address = pks.head, valueOpt = Option.empty, amount = 1, "test", "test", 4, Option.empty)
        val missingValueCandidates = requestsToBoxCandidates(Seq(assetIssueRequestWithoutValue), ergoBox.id, startHeight, parameters, Seq.empty).get.head
        missingValueCandidates.value > 0 shouldBe true

        val assetIssueRequest = AssetIssueRequest(address = pks.head, Some(1), amount = 1, "test-name", "test-description", 4, Option.empty)
        val validCandidate = requestsToBoxCandidates(Seq(assetIssueRequest), ergoBox.id, startHeight, parameters, Seq.empty).get.head
        validCandidate.value shouldBe 1
        validCandidate.additionalRegisters shouldBe
          Map(
            ErgoBox.R4 -> ByteArrayConstant("test-name".getBytes("UTF-8")),
            ErgoBox.R5 -> ByteArrayConstant("test-description".getBytes("UTF-8")),
            ErgoBox.R6 -> ByteArrayConstant("4".getBytes("UTF-8")),
          )
        validCandidate.additionalTokens.toArray.toMap shouldBe Map(ergoBox.id.toColl -> 1)
        validCandidate.creationHeight shouldBe startHeight
        validCandidate.ergoTree shouldBe pks.head.script
    }
  }

  property("it should get scan confirmed and unconfirmed transactions") {
    forAll(Gen.nonEmptyListOf(trackedBoxGen), modifierIdGen) { case (boxes, txId) =>
      withVersionedStore(10) { versionedStore =>
        withStore { store =>
          val allBoxes = {
            val unspentBoxes = boxes.map(bx => bx.copy(spendingHeightOpt = None, spendingTxIdOpt = None, scans = Set(ScanId @@ 0.shortValue())))
            val spentBox = boxes.head.copy(spendingHeightOpt = Some(100), spendingTxIdOpt = Some(txId), scans = Set(ScanId @@ 0.shortValue()))
            unspentBoxes :+ spentBox
          }
          val encodedBoxes = allBoxes.map { box =>
            Base16.encode(ErgoBoxSerializer.toBytes(box.box))
          }

          val paymentRequest = PaymentRequest(pks.head, 50000, Array.empty, Map.empty)
          val boxSelector = new ReplaceCompactCollectBoxSelector(settings.walletSettings.maxInputs, settings.walletSettings.optimalInputs, None)

          val walletService = new ErgoWalletServiceImpl(ergoSettings)
          val unconfirmedTx = UnconfirmedTransaction(
            walletService.generateTransaction(
              initialState(store, versionedStore),
              boxSelector,
              Seq(paymentRequest),
              inputsRaw = encodedBoxes,
              dataInputsRaw = Seq.empty,
              sign = true
            ).get.asInstanceOf[ErgoTransaction], None)

          // let's create wallet state with an unconfirmed transaction in mempool
          val wState = initialState(store, versionedStore, Some(new FakeMempool(Seq(unconfirmedTx))))
          val signedTx1 =
            walletService.generateTransaction(wState, boxSelector, Seq(paymentRequest), inputsRaw = encodedBoxes, dataInputsRaw = Seq.empty, sign = true)
              .get.asInstanceOf[ErgoTransaction]
          val walletTx1 = WalletTransaction(signedTx1, 100, Seq(ScanId @@ 0.shortValue()))

          // let's update wallet registry with a transaction from a block
          val genesisBlock = makeGenesisBlock(pks.head.pubkey, randomNewAsset)
          wState.registry.updateOnBlock(ScanResults(allBoxes, ArraySeq.empty, Seq(walletTx1)), genesisBlock.id, blockHeight = 100).get

          // transaction should be retrieved by only a scan id that was associated with it
          val txs1 = walletService.getScanTransactions(wState, ScanId @@ 0.shortValue(), 100)
          assert(txs1.nonEmpty)
          val txs2 = walletService.getScanTransactions(wState, ScanId @@ 1.shortValue(), 100)
          assert(txs2.isEmpty)

          // let's test that unconfirmed transaction is retrieved
          val scanId =
            walletService.addScan(wState, ScanRequest("foo", EqualsScanningPredicate(R1, ByteArrayConstant(pks.head.script.bytes)), Some(ScanWalletInteraction.Off), Some(false)))
              .get._1.scanId

          val txs3 = walletService.getScanTransactions(wState, scanId, 100, includeUnconfirmed = true)
          txs3.size shouldBe 1

          txs3.head.wtx.tx.id shouldBe unconfirmedTx.transaction.id
        }
      }
    }
  }

  property("it should get spent and unspent wallet boxes") {
    forAll(Gen.nonEmptyListOf(trackedBoxGen), modifierIdGen) { case (boxes, txId) =>
      withVersionedStore(10) { versionedStore =>
        withStore { store =>
          val wState = initialState(store, versionedStore)
          val blockId = modifierIdGen.sample.get
          val unspentBoxes = boxes.map(bx => bx.copy(spendingHeightOpt = None, spendingTxIdOpt = None, scans = Set(PaymentsScanId)))
          val spentBox = boxes.head.copy(spendingHeightOpt = Some(10000), spendingTxIdOpt = Some(txId), scans = Set(PaymentsScanId))
          val allBoxes = unspentBoxes :+ spentBox
          wState.registry.updateOnBlock(ScanResults(allBoxes, ArraySeq.empty, ArraySeq.empty), blockId, 100).get

          val walletService = new ErgoWalletServiceImpl(settings)
          val actualUnspentOnlyWalletBoxes = walletService.getWalletBoxes(wState, unspentOnly = true, considerUnconfirmed = false).toList
          val expectedUnspentOnlyWalletBoxes = unspentBoxes.map(x => WalletBox(x, wState.fullHeight)).sortBy(_.trackedBox.inclusionHeightOpt)
          actualUnspentOnlyWalletBoxes should contain theSameElementsAs expectedUnspentOnlyWalletBoxes

          val actualWalletBoxes = walletService.getWalletBoxes(wState, unspentOnly = false, considerUnconfirmed = false).toList
          val expectedWalletBoxes = allBoxes.map(x => WalletBox(x, wState.fullHeight)).sortBy(_.trackedBox.inclusionHeightOpt)
          actualWalletBoxes should contain theSameElementsAs expectedWalletBoxes
        }
      }
    }
  }

  property("it should generate signed and unsigned transaction") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)

        val encodedBoxes =
          boxesAvailable(makeGenesisBlock(pks.head.pubkey, randomNewAsset), pks.head.pubkey)
            .map { box =>
              Base16.encode(ErgoBoxSerializer.toBytes(box))
            }
        val paymentRequest = PaymentRequest(pks.head, 50000, Array.empty, Map.empty)
        val boxSelector = new ReplaceCompactCollectBoxSelector(settings.walletSettings.maxInputs, settings.walletSettings.optimalInputs, None)

        val (tx, inputs, dataInputs) = generateUnsignedTransaction(wState, boxSelector, Seq(paymentRequest), inputsRaw = encodedBoxes, dataInputsRaw = Seq.empty).get
        dataInputs shouldBe empty
        inputs.size shouldBe 1
        tx.inputs.size shouldBe 1
        tx.outputs.size shouldBe 2
        tx.outputs.map(_.value).sum shouldBe inputs.map(_.value).sum

        val walletService = new ErgoWalletServiceImpl(settings)
        val signedTx = walletService.generateTransaction(wState, boxSelector, Seq(paymentRequest), inputsRaw = encodedBoxes, dataInputsRaw = Seq.empty, sign = true).get.asInstanceOf[ErgoTransaction]

        ErgoSignature.verify(signedTx.messageToSign, signedTx.inputs.head.spendingProof.proof, pks.head.pubkey.value) shouldBe true
        signedTx.inputs.size shouldBe 1
        signedTx.outputs.size shouldBe 2

      }
    }
  }

  property("it should not generate a transaction with a change box below the minimum value") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        val boxSelector = new ReplaceCompactCollectBoxSelector(settings.walletSettings.maxInputs, settings.walletSettings.optimalInputs, None)
        val input = Seq(Base16.encode(ErgoBoxSerializer.toBytes(testBox(1000000000L, pks.head.script, 0))))
        def generate(change: Long) =
          generateUnsignedTransaction(wState, boxSelector, Seq(PaymentRequest(pks.head, 1000000000L - change, Array.empty, Map.empty)), input, Seq.empty)

        generate(0L).get._1.outputs.size shouldBe 1
        generate(1L).failed.get.getMessage should include("in an output box")
        generate(100000L).get._1.outputs.last.value shouldBe 100000L
      }
    }
  }

  property("it should split change by size only if there is no valid transaction otherwise") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        val selector = new ReplaceCompactCollectBoxSelector(3, 3, None)
        def token(i: Int) = Blake2b256(s"token$i").toTokenId
        def generate(request: TransactionGenerationRequest, boxes: Seq[ErgoBox]) =
          generateUnsignedTransaction(wState, selector, Seq(request), boxes.map(b => Base16.encode(ErgoBoxSerializer.toBytes(b))), Seq.empty)
        val payment = PaymentRequest(pks.head, 1000000000L, Array.empty, Map.empty)

        // change of 27000 nanoERG is just enough for the change box of 75 bytes, so the usual selection is used
        val boxes = Seq(100000L, 499900000L, 500027000L).map(v => testBox(v, pks.head.script, 0))
        val spare = testBox(200000L, pks.head.script, 0)
        val (tx1, inputs1, _) = generate(payment, boxes :+ spare).get
        inputs1 shouldBe boxes
        tx1.outputs.last.bytes.length shouldBe 75
        tx1.outputs.map(_.value) shouldBe Seq(1000000000L, 27000L)

        // there is no second try for asset issuance, as id of the asset is id of the first box available
        val issue = AssetIssueRequest(pks.head, Some(1000000000L), 1L, "name", "description", 0, None)
        val (tx2, inputs2, _) = generate(issue, boxes :+ spare).get
        inputs2 shouldBe boxes
        tx2.outputs.head.additionalTokens.toArray.map(_._1) shouldBe Array(inputs2.head.id.toTokenId)
        val tooManyTokens = (0 until 2).map(i => testBox(600000000L, pks.head.script, 0, (0 until 50).map(j => token(i * 50 + j) -> Long.MaxValue)))
        generate(issue, tooManyTokens).failed.get.getMessage should include("Output box is too big")
        val issueWithDust = AssetIssueRequest(pks.head, Some(1000000000L - 1L), 1L, "name", "description", 0, None)
        generate(issueWithDust, Seq(testBox(1000000000L, pks.head.script, 0))).failed.get.getMessage should include("Not enough nanoERGs (1)")

        // 100 tokens with big amounts do not fit into one box
        val (tx3, _, _) = generate(payment, tooManyTokens).get
        tx3.outputs.size shouldBe 3
        tx3.outputs.map(_.value).sum shouldBe 1200000000L
        tx3.outputs.flatMap(_.additionalTokens.toArray).toSet shouldBe tooManyTokens.flatMap(_.additionalTokens.toArray).toSet

        // less than MinBoxValue is enough for a change box with one token
        val oneToken = testBox(1000100000L, pks.head.script, 0, Seq(token(0) -> 55L))
        generate(payment, Seq(oneToken)).get._1.outputs.last.additionalTokens.toArray shouldBe Array(token(0) -> 55L)
      }
    }
  }

  property("second try should use current minimum value per byte and height") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val selector = new ReplaceCompactCollectBoxSelector(3, 3, None)
        val token = Blake2b256("token").toTokenId
        // change box with one token and creation height 0 is of 108 bytes
        Seq(360, 400, 200).foreach { minValuePerByte =>
          val params = new Parameters(parameters.height,
            parameters.parametersTable.updated(Parameters.MinValuePerByteIncrease, minValuePerByte), parameters.proposedUpdate)
          val wState = initialState(store, versionedStore).copy(parameters = params)
          def generate(change: Long) = {
            val input = Seq(Base16.encode(ErgoBoxSerializer.toBytes(testBox(1000000000L + change, pks.head.script, 0, Seq(token -> 1L)))))
            generateUnsignedTransaction(wState, selector, Seq(PaymentRequest(pks.head, 1000000000L, Array.empty, Map.empty)), input, Seq.empty)
          }
          val change = generate(108L * minValuePerByte).get._1.outputs.last
          change.bytes.length shouldBe 108
          change.value shouldBe 108L * minValuePerByte
          generate(108L * minValuePerByte - 1).isFailure shouldBe true
        }
      }
    }
  }

  property("second try should pick one more box only if change or payment to re-emission contract is not funded") {
    def token(i: Int) = Blake2b256(s"token$i").toTokenId
    def id(i: Int) = bytesToId(Blake2b256(s"token$i"))
    // ids in the test settings are too short for a token in a box
    object WalletSupport extends ErgoWalletSupport {
      override val ergoSettings: ErgoSettings = settings.copy(chainSettings = settings.chainSettings.copy(
        reemission = settings.chainSettings.reemission.copy(
          reemissionTokenId = id(1000), reemissionNftId = id(1001))))
      def generate(state: ErgoWalletState, selector: ReplaceCompactCollectBoxSelector, requests: Seq[PaymentRequest], boxes: Seq[ErgoBox]) =
        generateUnsignedTransaction(state, selector, requests, boxes.map(b => Base16.encode(ErgoBoxSerializer.toBytes(b))), Seq.empty).get
    }
    val reemissionData = ReemissionData(id(1001), id(1000))
    def box(value: Long, tokens: (ErgoBox.TokenId, Long)*) = testBox(value, pks.head.script, 0, tokens)
    def payment(value: Long, tokens: (ErgoBox.TokenId, Long)*) = PaymentRequest(pks.head, value, tokens.toArray, Map.empty)

    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        val selector = new ReplaceCompactCollectBoxSelector(100, 3, None)

        // change box with one token is of 108 bytes, or of 109 bytes if its index is 128 or more
        val boxes = Seq(box(100000000L), box(400000000L), box(500000000L + 108 * 360, token(0) -> 1L), box(200000L))
        def payments(count: Int) = Seq.fill(count - 1)(payment(1000000L)) :+ payment(1000000000L - (count - 1) * 1000000L)
        WalletSupport.generate(wState, selector, payments(127), boxes)._2 shouldBe boxes.take(3)
        val (tx1, inputs1, _) = WalletSupport.generate(wState, selector, payments(128), boxes)
        inputs1 shouldBe boxes
        tx1.outputs.last.value shouldBe 108 * 360 + 200000L

        // one re-emission token is not enough to pay for a box with re-emission contract
        val withReemission = Seq(box(100000000L), box(400000000L), box(500100001L, token(1000) -> 1L), box(400000L, token(1000) -> 200000L))
        val (tx2, inputs2, _) = WalletSupport.generate(wState, new ReplaceCompactCollectBoxSelector(100, 3, Some(reemissionData)), Seq(payment(1000000000L)), withReemission)
        inputs2 shouldBe withReemission
        tx2.outputs.map(_.value) shouldBe Seq(1000000000L, 200001L, 300000L)

        // 99 tokens with small amounts need one change box only, so the last box is not needed
        val manyTokens = box(501300000L, (0 until 100).map(i => token(i) -> 1L): _*)
        val withAsset = Seq(box(100000000L, token(0) -> 1L), box(400000000L, token(0) -> 1L), manyTokens, box(200000L, token(0) -> 1L))
        val (tx3, inputs3, _) = WalletSupport.generate(wState, new ReplaceCompactCollectBoxSelector(3, 3, None), Seq(payment(1000000000L, token(0) -> 2L)), withAsset)
        inputs3 shouldBe withAsset.take(3)
        tx3.outputs.map(_.additionalTokens.length) shouldBe Seq(1, 100)
      }
    }
  }

  property("second try should be refused if ERG or tokens are not preserved") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        def token(i: Int) = Blake2b256(s"token$i").toTokenId
        // change does not fit into one box, so there is the second try
        val boxes = (0 until 2).map(i => testBox(600000000L, pks.head.script, 0, (0 until 50).map(j => token(i * 50 + j) -> Long.MaxValue)))

        // selector with result of the second try changed
        def selector(change: Seq[ErgoBoxAssets] => (Seq[ErgoBoxAssets], Option[ErgoBoxAssets])) =
          new ReplaceCompactCollectBoxSelector(3, 3, None) {
            override def withChangeBySize(changeBySize: DefaultBoxSelector.ChangeBySize): ReplaceCompactCollectBoxSelector =
              new ReplaceCompactCollectBoxSelector(3, 3, None, Some(changeBySize)) {
                override def select[T <: ErgoBoxAssets](inputBoxes: Iterator[T],
                                                        externalFilter: T => Boolean,
                                                        targetBalance: Long,
                                                        targetAssets: TokensMap): Either[BoxSelectionError, BoxSelectionResult[T]] =
                  super.select(inputBoxes, externalFilter, targetBalance, targetAssets).right.map { res =>
                    val (changeBoxes, payToReemission) = change(res.changeBoxes)
                    new BoxSelectionResult(res.inputBoxes, changeBoxes, payToReemission)
                  }
              }
          }
        def generate(change: Seq[ErgoBoxAssets] => (Seq[ErgoBoxAssets], Option[ErgoBoxAssets])) =
          generateUnsignedTransaction(wState, selector(change), Seq(PaymentRequest(pks.head, 1000000000L, Array.empty, Map.empty)),
            boxes.map(b => Base16.encode(ErgoBoxSerializer.toBytes(b))), Seq.empty)

        generate(changeBoxes => changeBoxes -> None).get._1.outputs.flatMap(_.additionalTokens.toArray).size shouldBe 100

        // one token is lost
        generate { changeBoxes =>
          val first = changeBoxes.head
          (ErgoBoxAssetsHolder(first.value, first.tokens.tail) +: changeBoxes.tail) -> None
        }.isFailure shouldBe true

        // some ERG is lost
        generate { changeBoxes =>
          val first = changeBoxes.head
          (ErgoBoxAssetsHolder(first.value - 1, first.tokens) +: changeBoxes.tail) -> None
        }.isFailure shouldBe true

        // payment to re-emission contract, but no re-emission tokens are spent
        generate { changeBoxes =>
          val first = changeBoxes.head
          (ErgoBoxAssetsHolder(first.value - 1000000L, first.tokens) +: changeBoxes.tail) -> Some(ErgoBoxAssetsHolder(1000000L))
        }.isFailure shouldBe true
      }
    }
  }

  property("second try should burn requested tokens only") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        val selector = new ReplaceCompactCollectBoxSelector(3, 3, None)
        def token(i: Int) = Blake2b256(s"token$i").toTokenId
        // change is less than MinBoxValue, so there is the second try
        val box = testBox(1000200000L, pks.head.script, 0, (0 until 3).map(i => token(i) -> 5L))
        val requests = Seq(
          PaymentRequest(pks.head, 1000000000L, Array.empty, Map.empty),
          BurnTokensRequest(Array(token(0) -> 5L, token(1) -> 2L))
        )
        val (tx, _, _) = generateUnsignedTransaction(wState, selector, requests, Seq(Base16.encode(ErgoBoxSerializer.toBytes(box))), Seq.empty).get
        tx.outputs.flatMap(_.additionalTokens.toArray).toSet shouldBe Set(token(1) -> 3L, token(2) -> 5L)
      }
    }
  }

  property("asset issuance should be independent of burn request order") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val wState = initialState(store, versionedStore)
        val existingAssetAmount = 10L
        val burnAmount = 3L
        val issueAmount = 7L
        val inputBoxes = boxesAvailable(
          makeGenesisBlock(pks.head.pubkey, Seq(newAssetIdStub -> existingAssetAmount)),
          pks.head.pubkey
        )
        val existingTokenId = inputBoxes.flatMap(_.additionalTokens.toArray).head._1
        val encodedBoxes = inputBoxes.map(box => Base16.encode(ErgoBoxSerializer.toBytes(box)))
        val burnRequest = BurnTokensRequest(Array(existingTokenId -> burnAmount))
        val paymentRequest = PaymentRequest(pks.head, 1000000L, Array.empty, Map.empty)
        val issueRequest = AssetIssueRequest(
          address = pks.head,
          valueOpt = Some(10000000L),
          amount = issueAmount,
          name = "test-name",
          description = "test-description",
          decimals = 4,
          registers = Option.empty
        )
        val boxSelector = new ReplaceCompactCollectBoxSelector(
          settings.walletSettings.maxInputs,
          settings.walletSettings.optimalInputs,
          None
        )

        val requestOrders = Seq(
          Seq(burnRequest, issueRequest),
          Seq(issueRequest, burnRequest)
        ) ++ Seq(burnRequest, issueRequest, paymentRequest).permutations.toSeq

        requestOrders.foreach { requests =>
          val result = generateUnsignedTransaction(
            wState,
            boxSelector,
            requests,
            inputsRaw = encodedBoxes,
            dataInputsRaw = Seq.empty
          )
          val requestOrder = requests.map(_.getClass.getSimpleName).mkString(", ")
          withClue(s"request order: $requestOrder; failure: ${result.failed.map(_.getMessage).toOption}") {
            result.isSuccess shouldBe true
          }

          val (tx, selectedInputs, _) = result.get
          val issuedTokenId = selectedInputs.head.id.toTokenId
          val issueOutputs = tx.outputCandidates.filter(
            _.additionalTokens.toArray.exists { case (tokenId, _) => tokenId == issuedTokenId }
          )
          issueOutputs should have size 1
          issueOutputs.head.value shouldBe issueRequest.valueOpt.get
          issueOutputs.head.ergoTree shouldBe pks.head.script
          issueOutputs.head.additionalTokens.toArray should contain(issuedTokenId -> issueAmount)
          issueOutputs.head.additionalRegisters shouldBe Map(
            ErgoBox.R4 -> ByteArrayConstant("test-name".getBytes("UTF-8")),
            ErgoBox.R5 -> ByteArrayConstant("test-description".getBytes("UTF-8")),
            ErgoBox.R6 -> ByteArrayConstant("4".getBytes("UTF-8"))
          )

          if (requests.contains(paymentRequest)) {
            val paymentOutputs = tx.outputCandidates.filter(_.value == paymentRequest.value)
            paymentOutputs should have size 1
            paymentOutputs.head.ergoTree shouldBe pks.head.script
            paymentOutputs.head.additionalTokens.toArray shouldBe empty
            paymentOutputs.head.additionalRegisters shouldBe empty
          }

          selectedInputs
            .flatMap(_.additionalTokens.toArray)
            .collect { case (tokenId, amount) if tokenId == issuedTokenId => amount }
            .sum shouldBe 0L
          tx.outputCandidates
            .flatMap(_.additionalTokens.toArray)
            .collect { case (tokenId, amount) if tokenId == issuedTokenId => amount }
            .sum shouldBe issueAmount

          val selectedExistingAmount = selectedInputs
            .flatMap(_.additionalTokens.toArray)
            .collect { case (tokenId, amount) if tokenId == existingTokenId => amount }
            .sum
          val outputExistingAmount = tx.outputCandidates
            .flatMap(_.additionalTokens.toArray)
            .collect { case (tokenId, amount) if tokenId == existingTokenId => amount }
            .sum
          selectedExistingAmount - outputExistingAmount shouldBe burnAmount
          selectedInputs.map(_.value).sum shouldBe tx.outputCandidates.map(_.value).sum
        }
      }
    }
  }

  property("it should process unlock using preEip3Derivation") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletState = initialState(store, versionedStore)
        val unlockedWalletState = processUnlock(walletState, masterKey, usePreEip3Derivation = true).get
        unlockedWalletState.storage.readAllKeys().size shouldBe 1
        unlockedWalletState.storage.readAllKeys() should contain(masterKey.publicKey)
        unlockedWalletState.walletVars.proverOpt shouldNot be(empty)
      }
    }
  }

  property("it should process unlock without preEip3Derivation") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletState = initialState(store, versionedStore)
        val unlockedWalletState = processUnlock(walletState, masterKey, usePreEip3Derivation = false).get
        unlockedWalletState.storage.readAllKeys().size shouldBe 1
        unlockedWalletState.storage.readChangeAddress shouldNot be(empty)
        unlockedWalletState.walletVars.proverOpt shouldNot be(empty)
      }
    }
  }

  property("it should lock/unlock wallet") {
    withInitializationFixture { fixture =>
      val walletState = fixture.state.copy(
        walletVars = WalletVars(Some(defaultProver), Seq.empty, None)(fixture.settings), maxInputsToUse = 1000)
      val walletService = fixture.service
      val pass = Random.nextString(10)
      val initializedState = fixture.retain(walletService.initWallet(
        walletState, fixture.settings, SecretString.create(pass), Option.empty).get._2)

      // Wallet unlocked after init, so we're locking it
      val initLockedWalletState = fixture.retain(walletService.lockWallet(initializedState))
      initLockedWalletState.secretStorageOpt.get.isLocked shouldBe true
      initLockedWalletState.walletVars.proverOpt shouldBe empty

      val unlockedWalletState = fixture.retain(walletService.unlockWallet(initLockedWalletState, SecretString.create(pass), usePreEip3Derivation = true).get)
      unlockedWalletState.secretStorageOpt.get.isLocked shouldBe false
      unlockedWalletState.storage.readAllKeys().size shouldBe 1
      unlockedWalletState.walletVars.proverOpt shouldNot be(empty)

      val lockedWalletState = fixture.retain(walletService.lockWallet(unlockedWalletState))
      lockedWalletState.secretStorageOpt.get.isLocked shouldBe true
      lockedWalletState.walletVars.proverOpt shouldBe empty

      val finalUnlockedState = fixture.retain(walletService.unlockWallet(lockedWalletState, SecretString.create(pass), usePreEip3Derivation = true).get)
      finalUnlockedState.secretStorageOpt.get.isLocked shouldBe false
      finalUnlockedState.storage.readAllKeys().size shouldBe 1
      finalUnlockedState.walletVars.proverOpt shouldNot be(empty)
    }
  }

  property("wallet service initializes beside unrelated shared files") {
    withInitializationFixture { fixture =>
      val storageSettings = fixture.settings.walletSettings.secretStorage
      val directory = new File(storageSettings.secretDir)
      Files.createDirectories(directory.toPath)
      Seq("history", "state", "peers").foreach(name => Files.createDirectory(directory.toPath.resolve(name)))
      val invalidCandidate = Files.write(directory.toPath.resolve("unrelated.txt"), Array[Byte](1, 2, 3))
      val originalBytes = Files.readAllBytes(invalidCandidate)
      val before = directory.listFiles().map(_.getName).toSet

      fixture.service.readWallet(fixture.state, None, None, storageSettings)
        .secretStorageOpt shouldBe None

      val result = fixture.service.initWallet(fixture.state, fixture.settings,
        SecretString.create("synthetic next password"), None)

      val initialized = fixture.retain(result.get._2)
      initialized.secretStorageOpt shouldBe defined
      directory.listFiles().map(_.getName).toSet shouldBe
        (before + initialized.secretStorageOpt.get.secretFile.getName)
      Files.readAllBytes(invalidCandidate) shouldBe originalBytes
    }
  }

  property("wallet service loads a shared JSON wallet beside a large node file") {
    withInitializationFixture { fixture =>
      val storageSettings = fixture.settings.walletSettings.secretStorage
      val original = JsonSecretStorage.init(Array.fill[Byte](32)(1),
        SecretString.create("synthetic wallet password"), false)(storageSettings)
      val directory = new File(storageSettings.secretDir)
      val log = Files.write(directory.toPath.resolve("ergo.log"), Array.fill[Byte](65537)(1))

      val loaded = fixture.retain(
        fixture.service.readWallet(fixture.state, None, None, storageSettings))
      loaded.secretStorageOpt.get.secretFile shouldBe original.secretFile
      loaded.secretStorageOpt.get.unlock(SecretString.create("synthetic wallet password")) shouldBe 'success
      Files.size(log) shouldBe 65537L
    }
  }

  property("change address update should require an unlocked wallet") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletService = new ErgoWalletServiceImpl(settings)
        val unlockedState = processUnlock(
          initialState(store, versionedStore),
          masterKey,
          usePreEip3Derivation = true
        ).get
        val ownedAddress = unlockedState.walletVars.publicKeyAddresses.head
        val lockedState = walletService.lockWallet(unlockedState)

        val result = walletService.updateChangeAddress(lockedState, ownedAddress)

        result.isFailure shouldBe true
        result.failed.get shouldBe a[WalletLockedForChangeAddress]
        result.failed.get.getMessage should include("locked")
        lockedState.storage.readChangeAddress shouldBe empty
      }
    }
  }

  property("change address update should reject an address not owned by the wallet") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletService = new ErgoWalletServiceImpl(settings)
        val unlockedState = processUnlock(
          initialState(store, versionedStore),
          masterKey,
          usePreEip3Derivation = true
        ).get
        val unownedAddress = P2PKAddress(
          DLogProverInput.random().publicImage
        )(settings.addressEncoder)

        val result = walletService.updateChangeAddress(unlockedState, unownedAddress)

        result.isFailure shouldBe true
        result.failed.get shouldBe a[ChangeAddressNotOwned]
        result.failed.get.getMessage should include("not owned")
        unlockedState.storage.readChangeAddress shouldBe empty
      }
    }
  }

  property("change address update should accept an address owned by an unlocked wallet") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val walletService = new ErgoWalletServiceImpl(settings)
        val unlockedState = processUnlock(
          initialState(store, versionedStore),
          masterKey,
          usePreEip3Derivation = true
        ).get
        val ownedAddress = unlockedState.walletVars.publicKeyAddresses.head

        walletService.updateChangeAddress(
          unlockedState,
          ownedAddress
        ) shouldBe Success(())
        unlockedState.storage.readChangeAddress shouldBe Some(ownedAddress)
      }
    }
  }

  property("change address lookup should ignore a persisted unowned address") {
    withVersionedStore(2) { versionedStore =>
      withStore { store =>
        val unlockedState = processUnlock(
          initialState(store, versionedStore),
          masterKey,
          usePreEip3Derivation = true
        ).get
        val unownedAddress = P2PKAddress(
          DLogProverInput.random().publicImage
        )(settings.addressEncoder)
        val rootAddress = P2PKAddress(
          unlockedState.walletVars.proverOpt.get.hdPubKeys.head.key
        )(settings.addressEncoder)

        unlockedState.storage.updateChangeAddress(unownedAddress).get

        unlockedState.getChangeAddress(settings.addressEncoder) shouldBe Some(rootAddress)
        unlockedState.storage.readChangeAddress shouldBe Some(unownedAddress)
      }
    }
  }

  property("it should derive private key correctly") {
    withInitializationFixture { fixture =>
      val pass = SecretString.create(Random.nextString(10))
      val mnemonic = "edge talent poet tortoise trumpet dose"

      val walletService = fixture.service
      val ws1 = fixture.state.copy(
        walletVars = WalletVars(Some(defaultProver), Seq.empty, None)(fixture.settings), maxInputsToUse = 1000)
      val ws2 = fixture.retain(walletService.initWallet(
        ws1, fixture.settings, pass, Some(SecretString.create(mnemonic))).get._2)
      ws2.secretStorageOpt.get.unlock(pass)

      val path = DerivationPath.fromEncoded("m/44/1/1/0/0").get
      val sk = ws2.secretStorageOpt.get.secret.get
      val pk = sk.derive(path).publicKey

      walletService.getPrivateKeyFromPath(ws2, pk.path).get.w shouldBe sk.derive(path).privateInput.w
    }
  }

  property("key derivation after init wallet") {
    withInitializationFixture { fixture =>
      val wpass = SecretString.create("y")
      val prover = ErgoProvingInterpreter(defaultRootSecret, parameters)
      val walletState = fixture.state.copy(
        walletVars = WalletVars(Some(prover), Seq.empty, None)(fixture.settings), maxInputsToUse = 1000)
      val walletService = fixture.service
      val ws = fixture.retain(walletService.initWallet(
        walletState,
        fixture.settings,
        walletPass = wpass,
        None
      ).get._2)

      ws.secretStorageOpt.get.unlock(wpass)
      ws.walletVars.trackedPubKeys.size shouldBe 1
      val uws = ws

      val uws2 = fixture.retain(walletService.deriveNextKey(uws, usePreEip3Derivation = true).get._2)
      uws2.walletVars.trackedPubKeys.size shouldBe 2

      val uws3 = fixture.retain(walletService.deriveNextKey(uws2, usePreEip3Derivation = false).get._2)
      uws3.walletVars.trackedPubKeys.size shouldBe 3
    }
  }

  property("key derivation after restoring wallet") {
    withInitializationFixture { fixture =>
      val wpass = SecretString.create("y")
      val prover = ErgoProvingInterpreter(defaultRootSecret, parameters)
      val walletState = fixture.state.copy(
        walletVars = WalletVars(Some(prover), Seq.empty, None)(fixture.settings), maxInputsToUse = 1000)
      val walletService = fixture.service
      val ws = fixture.retain(walletService.restoreWallet(
        walletState,
        fixture.settings,
        mnemonic = SecretString.create("x"),
        mnemonicPassOpt = None,
        walletPass = wpass,
        usePre1627KeyDerivation = false
      ).get)

      ws.secretStorageOpt.get.unlock(wpass)
      ws.walletVars.trackedPubKeys.size shouldBe 1
      val uws = ws

      val uws2 = fixture.retain(walletService.deriveNextKey(uws, false).get._2)
      uws2.walletVars.trackedPubKeys.size shouldBe 2

      val uws3 = fixture.retain(walletService.deriveNextKey(uws2, false).get._2)
      uws3.walletVars.trackedPubKeys.size shouldBe 3
    }
  }

}
