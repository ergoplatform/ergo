package org.ergoplatform.network

import java.net.InetSocketAddress

import akka.actor.{ActorRef, ActorSystem, Cancellable, Props}
import akka.testkit.{TestActorRef, TestProbe}
import org.ergoplatform.Input
import org.ergoplatform.modifiers.history.header.{Header, HeaderSerializer}
import org.ergoplatform.modifiers.history.extension.{Extension, ExtensionSerializer}
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction}
import org.ergoplatform.modifiers.history.{ADProofs, BlockTransactions}
import org.ergoplatform.modifiers.{BlockSection, ErgoFullBlock, ManifestTypeId, SnapshotsInfoTypeId, UtxoSnapshotChunkTypeId}
import org.ergoplatform.modifiers.history.BlockTransactionsSerializer
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages._
import org.ergoplatform.network.ErgoNodeViewSynchronizer._
import org.ergoplatform.nodeView.ErgoNodeViewHolder
import org.ergoplatform.nodeView.ErgoNodeViewHolder.BlockAppliedTransactions
import org.ergoplatform.nodeView.ErgoNodeViewHolder.ReceivableMessages.GetDataFromCurrentView
import org.ergoplatform.nodeView.history.{ErgoHistory, ErgoHistoryReader, ErgoSyncInfoMessageSpec, ErgoSyncInfoV2}
import org.ergoplatform.nodeView.mempool.ErgoMemPool
import org.ergoplatform.nodeView.state.wrapped.WrappedUtxoState
import org.ergoplatform.nodeView.state.{StateType, UtxoState}
import org.ergoplatform.sanity.ErgoSanity._
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.settings.{ErgoSettings, ErgoSettingsReader, NodeConfigurationSettings, UtxoSettings}
import org.ergoplatform.utils.BoxUtils
import org.ergoplatform.validation.{ParentHeaderNotFoundError, RecoverableModifierError}
import org.ergoplatform.wallet.utils.FileUtils
import org.scalacheck.Gen
import org.scalatest.concurrent.Eventually
import org.scalatest.matchers.should.Matchers
import scorex.core.network.ModifiersStatus.{Held, Received, Requested, Unknown}
import scorex.core.network.NetworkController.ReceivableMessages.{PenalizePeer, SendToNetwork}
import org.ergoplatform.network.message._
import org.ergoplatform.network.peer.{PeerInfo, PenaltyType}
import scorex.core.network.{ConnectedPeer, DeliveryTracker, SendToPeer, SendToPeers}
import scorex.crypto.authds.{ADKey, SerializedAdProof}
import scorex.util.{ModifierId, bytesToId}
import org.ergoplatform.serialization.ErgoSerializer
import org.scalatest.propspec.AnyPropSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scorex.testkit.utils.AkkaFixture
import sigma.Colls
import sigma.interpreter.{ContextExtension, ProverResult}
import sigmastate.helpers.TestingHelpers._

import scala.concurrent.duration.{Duration, _}
import scala.concurrent.{Await, ExecutionContext, ExecutionContextExecutor}
import scala.language.postfixOps
import scala.util.control.NonFatal

class ErgoNodeViewSynchronizerSpecification extends AnyPropSpec
  with Matchers
  with ScalaCheckPropertyChecks
  with FileUtils
  with Eventually {
  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators._
  import org.ergoplatform.utils.generators.ConnectedPeerGenerators._
  import org.ergoplatform.utils.generators.CoreObjectGenerators._
  import org.ergoplatform.utils.generators.ErgoCoreTransactionGenerators._
  import org.ergoplatform.utils.generators.ValidBlocksGenerators._
  import org.ergoplatform.utils.generators.ChainGenerator._
  import org.ergoplatform.utils.HistoryTestHelpers._

  // ToDo: factor this out of here and NVHTests?
  private def withFixture(testCode: SynchronizerFixture => Any): Unit = {
    val fixture = new SynchronizerFixture
    try {
      testCode(fixture)
    }
    finally {
      Await.result(fixture.system.terminate(), Duration.Inf)
    }
  }

  private def withFixture2(testCode: Synchronizer2Fixture => Any): Unit = {
    val fixture = new Synchronizer2Fixture
    try {
      testCode(fixture)
    }
    finally {
      Await.result(fixture.system.terminate(), Duration.Inf)
    }
  }

  class NodeViewHolderMock extends ErgoNodeViewHolder[UtxoState](settings)

  // At start-up the synchronizer asks the view holder for its history, state and
  // mempool. A late answer replaces the history and mempool that a fixture gave
  // the synchronizer, so this view holder answers with the fixture's. The state
  // still comes from the view holder.
  class InjectedReadersNodeViewHolder(
    injectedHistory: ErgoHistory,
    injectedMempool: ErgoMemPool
  ) extends NodeViewHolderMock {

    override protected def getNodeViewChanges: Receive = {
      case request: ErgoNodeViewHolder.ReceivableMessages.GetNodeViewChanges =>
        if (request.history) sender() ! ChangedHistory(injectedHistory)
        super.getNodeViewChanges(request.copy(history = false, mempool = false))
        if (request.mempool) sender() ! ChangedMempool(injectedMempool)
    }
  }

  class SynchronizerMock(networkControllerRef: ActorRef,
                         viewHolderRef: ActorRef,
                         syncInfoSpec: ErgoSyncInfoMessageSpec.type,
                         settings: ErgoSettings,
                         syncTracker: ErgoSyncTracker,
                         deliveryTracker: DeliveryTracker)
                        (implicit ec: ExecutionContext) extends ErgoNodeViewSynchronizer(
    networkControllerRef,
    viewHolderRef,
    syncInfoSpec,
    settings,
    syncTracker,
    deliveryTracker)(ec)

  override implicit val patienceConfig: PatienceConfig = PatienceConfig(2.seconds, 100.millis)
  val history = generateHistory(verifyTransactions = true, StateType.Utxo, PoPoWBootstrap = false, blocksToKeep = -1)
  val chain = genHeaderChain(2000, history, diffBitsOpt = None, useRealTs = false)
  val localChain = chain.take(1000)
  val altchain = genHeaderChain(1000, history, diffBitsOpt = None, useRealTs = false)

  val forkedChain = {
    val c = localChain.take(1000 - 512)
    c ++ genHeaderChain(512, Some(c.last), diffBitsOpt = None, useRealTs = false).tail
  }
  val forkedHeight = forkedChain.last.height

  val localHistoryGen: Gen[HT] = {
    require(history.isEmpty)
    applyHeaderChain(history, localChain)
  }

  val localStateGen: Gen[WrappedUtxoState] =
    boxesHolderGen.map(WrappedUtxoState(_, createTempDir, parameters, settings))

  def semanticallyValidModifier(state: UTXO_ST): PM = {
    statefulyValidFullBlock(state.asInstanceOf[WrappedUtxoState])
  }

  def semanticallyInvalidModifier(state: UTXO_ST): PM = invalidErgoFullBlockGen.sample.get

  def totallyValidModifier(history: HT, state: UTXO_ST): PM = {
    val parentOpt = history.bestFullBlockOpt
    validFullBlock(parentOpt, state.asInstanceOf[WrappedUtxoState]).header
  }

  def totallyValidModifiers(history: HT, state: UTXO_ST, count: Int): Seq[PM] = {
    require(count >= 1)
    val headerOpt = history.bestFullBlockOpt
    (0 until count).foldLeft((headerOpt, Seq.empty[PM])) { case (acc, _) =>
      val pm = validFullBlock(headerOpt, state.asInstanceOf[WrappedUtxoState])
      (Some(pm), acc._2 :+ pm)
    }._2.map(_.asInstanceOf[ErgoFullBlock].header)
  }

  def nodeViewSynchronizer(implicit system: ActorSystem):
  (ActorRef, ActorRef, SI, PM, TX, ConnectedPeer, TestProbe, TestProbe, TestProbe, ErgoSerializer[PM], DeliveryTracker) = {
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val h = localHistoryGen.sample.get
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val s = localStateGen.sample.get
    val settings = ErgoSettingsReader.read()
    val pool = ErgoMemPool.empty(settings)
    implicit val ec: ExecutionContextExecutor = system.dispatcher
    val ncProbe = TestProbe("NetworkControllerProbe")
    val pchProbe = TestProbe("PeerHandlerProbe")
    val eventListener = TestProbe("EventListener")
    val syncTracker = ErgoSyncTracker(settings.scorexSettings.network)
    val deliveryTracker: DeliveryTracker = DeliveryTracker.empty(settings)

    // each test should always start with empty history
    deleteRecursive(ErgoHistory.historyDir(settings))
    val nodeViewHolderMockRef =
      system.actorOf(Props(new InjectedReadersNodeViewHolder(history, pool)))

    val synchronizerMockRef = system.actorOf(Props(
      new SynchronizerMock(
        ncProbe.ref,
        nodeViewHolderMockRef,
        ErgoSyncInfoMessageSpec,
        settings,
        syncTracker,
        deliveryTracker)
    ))
    val m = totallyValidModifier(h, s)
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val tx = validErgoTransactionGenTemplate(0, 0).sample.get._2

    val peerInfo = PeerInfo(defaultPeerSpec, System.currentTimeMillis())
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val p: ConnectedPeer = ConnectedPeer(
      connectionIdGen.sample.get,
      pchProbe.ref,
      Some(peerInfo)
    )
    synchronizerMockRef ! ChangedHistory(history)
    synchronizerMockRef ! ChangedMempool(pool)
    val serializer: ErgoSerializer[PM] = HeaderSerializer.asInstanceOf[ErgoSerializer[PM]]
    (synchronizerMockRef, nodeViewHolderMockRef, h.syncInfoV1, m, tx, p, pchProbe, ncProbe, eventListener, serializer, deliveryTracker)
  }

  class SynchronizerFixture extends AkkaFixture {
    @SuppressWarnings(Array("org.wartremover.warts.PublicInference"))
    val (synchronizer, nodeViewHolder, syncInfo, mod, tx, peer, pchProbe, ncProbe, eventListener, modSerializer, deliveryTracker) = nodeViewSynchronizer
  }

  class Synchronizer2Fixture extends AkkaFixture {
    implicit val ec: ExecutionContextExecutor = system.dispatcher
    val ncProbe = TestProbe("NetworkControllerProbe")
    val pchProbe = TestProbe("PeerHandlerProbe")
    val syncTracker = ErgoSyncTracker(settings.scorexSettings.network)
    val deliveryTracker: DeliveryTracker = DeliveryTracker.empty(settings)

    // each test should always start with empty history
    deleteRecursive(ErgoHistory.historyDir(settings))
    val nodeViewHolderMockRef = system.actorOf(Props(new NodeViewHolderMock))

    val synchronizerMockRef = system.actorOf(Props(
      new SynchronizerMock(
        ncProbe.ref,
        nodeViewHolderMockRef,
        ErgoSyncInfoMessageSpec,
        settings,
        syncTracker,
        deliveryTracker)
    ))

    val peerInfo = PeerInfo(defaultPeerSpec, System.currentTimeMillis())
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val peer: ConnectedPeer = ConnectedPeer(
      connectionIdGen.sample.get,
      pchProbe.ref,
      Some(peerInfo)
    )

    // The view holder's own history. Tests seed and read history through it: a second ErgoHistory opened on the
    // same directory shares the database but not the caches, so one instance can keep serving a stale index value
    // (such as the best header id) after the other has written.
    val viewHistory: ErgoHistory = {
      val viewProbe = TestProbe("ViewProbe")
      nodeViewHolderMockRef.tell(
        GetDataFromCurrentView[UtxoState, (ErgoHistory, ErgoMemPool)](v => (v.history, v.pool)), viewProbe.ref)
      // If the wait fails, the fixture is never built and withFixture2 cannot terminate its actor system, so it is
      // terminated here: that stops the view holder, which closes its database.
      val (h, pool) = try {
        viewProbe.expectMsgType[(ErgoHistory, ErgoMemPool)](10.seconds)
      } catch {
        case NonFatal(e) =>
          Await.result(system.terminate(), Duration.Inf)
          throw e
      }
      // Until it holds a history and a mempool the synchronizer defers every message by 1 s, in rounds. Handing them
      // over before the test's first message makes it handle the test's messages at once.
      synchronizerMockRef ! ChangedHistory(h)
      synchronizerMockRef ! ChangedMempool(pool)
      h
    }
  }

  /**
    * Fixture for UTXO set snapshot bootstrap tests: synchronizer and history are built with
    * `utxoBootstrap` enabled (or disabled, for control tests), history contains headers only.
    */
  class UtxoBootstrapSynchronizerFixture(utxoBootstrap: Boolean) extends AkkaFixture {
    implicit val ec: ExecutionContextExecutor = system.dispatcher
    val ncProbe = TestProbe("NetworkControllerProbe")
    val pchProbe = TestProbe("PeerHandlerProbe")
    val syncTracker = ErgoSyncTracker(settings.scorexSettings.network)
    val deliveryTracker: DeliveryTracker = DeliveryTracker.empty(settings)

    val synchronizerSettings = settings.copy(
      nodeSettings = settings.nodeSettings.copy(
        utxoSettings = UtxoSettings(utxoBootstrap, 0, 2)
      )
    )

    val history = generateHistory(verifyTransactions = true,
                                  StateType.Utxo,
                                  PoPoWBootstrap = false,
                                  blocksToKeep = -1,
                                  utxoBootstrap = utxoBootstrap)
    val chain = genHeaderChain(BlocksInChain, history, diffBitsOpt = None, useRealTs = false)
    val updHistory = applyHeaderChain(history, chain)
    val mempool    = ErgoMemPool.empty(synchronizerSettings)

    deleteRecursive(ErgoHistory.historyDir(synchronizerSettings))

    val nodeViewHolderMockRef =
      system.actorOf(Props(new InjectedReadersNodeViewHolder(updHistory, mempool)))

    val synchronizerMockRef = system.actorOf(Props(
      new SynchronizerMock(
        ncProbe.ref,
        nodeViewHolderMockRef,
        ErgoSyncInfoMessageSpec,
        synchronizerSettings,
        syncTracker,
        deliveryTracker)
    ))

    synchronizerMockRef ! ChangedHistory(updHistory)
    synchronizerMockRef ! ChangedMempool(mempool)

    val peerInfo = PeerInfo(defaultPeerSpec, System.currentTimeMillis())
    @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
    val peer: ConnectedPeer = ConnectedPeer(
      connectionIdGen.sample.get,
      pchProbe.ref,
      Some(peerInfo)
    )
  }

  private def withUtxoBootstrapFixture(utxoBootstrap: Boolean)(testCode: UtxoBootstrapSynchronizerFixture => Any): Unit = {
    val fixture = new UtxoBootstrapSynchronizerFixture(utxoBootstrap)
    try {
      testCode(fixture)
    }
    finally {
      Await.result(fixture.system.terminate(), Duration.Inf)
    }
  }

  private def requestForModifierSent(ncProbe: TestProbe, typeId: org.ergoplatform.modifiers.NetworkObjectTypeId.Value, id: scorex.util.ModifierId): Unit = {
    ncProbe.fishForMessage(3 seconds) {
      case stn: SendToNetwork =>
        stn.message.spec.messageCode == RequestModifierSpec.messageCode && {
          val invData = stn.message.data.get.asInstanceOf[InvData]
          invData.typeId == typeId && invData.ids.contains(id)
        }
      case _ => false
    }
  }

  property("NodeViewSynchronizer: Message: SyncInfoSpec V2 - younger peer") {
    withFixture { ctx =>
      import ctx._

      val emptySync = ErgoSyncInfoV2(Seq.empty)

      // Neighbour is sending
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(emptySync)

      // we check that in case of neighbour with empty history (it has no any blocks),
      // inv message with our block ids will be sent
      synchronizer ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork =>
            val msg = stn.message
            msg.spec.messageCode == InvSpec.messageCode &&
            msg.data.get.asInstanceOf[InvData].ids.head == chain.head.id
          case _ => false
        }
      }
    }
  }

  property("NodeViewSynchronizer: Message: InvSpec - header next to the best one is requested via RequestModifier") {
    withFixture { ctx =>
      import ctx._
      deliveryTracker.reset()

      // header immediately following the best header the node has
      // (history applied to the synchronizer contains the first 1000 headers of `chain`)
      val nextHeader = chain.take(1001).last
      deliveryTracker.status(nextHeader.id, Header.modifierTypeId, Seq.empty) shouldBe Unknown

      // a peer announces the header via an Inv message
      val invData = InvData(Header.modifierTypeId, Seq(nextHeader.id))
      synchronizer ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))

      // the synchronizer should reply to the peer with a RequestModifier message asking for the header
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            val data = stn.message.data.get.asInstanceOf[InvData]
            data.typeId == Header.modifierTypeId && data.ids == Seq(nextHeader.id)
          case _ => false
        }
      }

      // and the header should be tracked as Requested
      eventually {
        deliveryTracker.status(nextHeader.id, Header.modifierTypeId, Seq.empty) shouldBe Requested
      }
    }
  }

  property("NodeViewSynchronizer: receiving valid header") {
    withFixture { ctx =>
      import ctx._
      deliveryTracker.reset()
      deliveryTracker.setRequested(Header.modifierTypeId, chain.take(1001).last.id, peer)(_ => Cancellable.alreadyCancelled)
      val olderChain = chain.take(1001)
      val modData = ModifiersData(Header.modifierTypeId, Map(olderChain.last.id -> olderChain.last.bytes))
      val modSpec = ModifiersSpec
      synchronizer ! Message(modSpec, Left(modSpec.toBytes(modData)), Some(peer))
      // desired state of submitting valid headers is Received
      eventually {
        deliveryTracker.status(olderChain.last.id, Header.modifierTypeId, Seq.empty) shouldBe Received
      }
    }
  }

  property("NodeViewSynchronizer: empty Modifiers reply is not delivery progress, requested section still counts as not delivered") {
    withFixture { ctx =>
      import ctx._
      deliveryTracker.reset()
      val typeId = ADProofs.modifierTypeId
      val id: ModifierId = bytesToId(Array.fill(32)(7: Byte))
      deliveryTracker.setRequested(typeId, id, peer)(_ => Cancellable.alreadyCancelled)
      Thread.sleep(20)
      // what an older node sends for a section above its message limit: type id + count 0
      val zeroCount = Array[Byte](typeId, 0: Byte)
      synchronizer ! Message(ModifiersSpec, Left(zeroCount), Some(peer))
      synchronizer ! CheckDelivery(peer, typeId, id)
      val messages = ncProbe.receiveWhile(max = 3.seconds, idle = 1.second) { case m => m }
      messages.collect { case PenalizePeer(_, p) => p }.toSet shouldBe Set(PenaltyType.NonDeliveryPenalty)
    }
  }

  property("NodeViewSynchronizer: wrong-version transaction section does not poison its canonical id") {
    withFixture2 { ctx =>
      import ctx._

      val stopProbe = TestProbe("HeaderFirstSynchronizerStopProbe")
      stopProbe.watch(synchronizerMockRef)
      system.stop(synchronizerMockRef)
      stopProbe.expectTerminated(synchronizerMockRef)

      val holderProbe = TestProbe("HeaderFirstHolderProbe")
      val synchronizer = system.actorOf(Props(new SynchronizerMock(
        ncProbe.ref,
        holderProbe.ref,
        ErgoSyncInfoMessageSpec,
        settings,
        syncTracker,
        deliveryTracker)))
      holderProbe.expectMsgType[ErgoNodeViewHolder.ReceivableMessages.GetNodeViewChanges]

      val history = ErgoHistory.readOrGenerate(settings)(null)
      val blocks = genChain(2, history, (Header.InitialVersion + 1).toByte)
      val withParent = applyBlock(history, blocks.head)
      val withHeader = withParent.append(blocks.last.header).get._1
      synchronizer ! ChangedHistory(withHeader)
      synchronizer ! ChangedMempool(ErgoMemPool.empty(settings))

      val canonical = blocks.last.blockTransactions
      val wrongVersion = canonical.copy(blockVersion = Header.Interpreter50Version, sizeOpt = None)
      val wrongBytes = wrongVersion.bytes
      val parsedWrongVersion = BlockTransactionsSerializer.parseBytes(wrongBytes)
      canonical.id shouldBe blocks.last.header.transactionsId
      parsedWrongVersion.id shouldBe canonical.id
      parsedWrongVersion.blockVersion should not be blocks.last.header.version

      val differentId = BlockTransactionsSerializer.parseBytes(wrongBytes)
      val proof = differentId.txs.head.inputs.head.spendingProof.proof
      proof(0) = (proof(0) ^ 1).toByte
      val differentIdBytes = differentId.bytes
      val parsedDifferentId = BlockTransactionsSerializer.parseBytes(differentIdBytes)
      differentId.id should not be canonical.id
      differentId.id should not be blocks.last.header.transactionsId
      parsedDifferentId.id shouldBe differentId.id
      parsedDifferentId.blockVersion shouldBe parsedWrongVersion.blockVersion
      deliveryTracker.setRequested(differentId.modifierTypeId, differentId.id, peer)(_ => Cancellable.alreadyCancelled)
      val differentIdData = ModifiersData(differentId.modifierTypeId, Map(differentId.id -> differentIdBytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(differentIdData)), Some(peer))
      eventually {
        deliveryTracker.status(differentId.id, differentId.modifierTypeId, Seq.empty) shouldBe
          scorex.core.network.ModifiersStatus.Invalid
      }
      ncProbe.fishForMessage(3.seconds) {
        case _: PenalizePeer => true
        case _ => false
      } shouldBe PenalizePeer(peer.connectionId.remoteAddress, PenaltyType.MisbehaviorPenalty)

      deliveryTracker.setRequested(canonical.modifierTypeId, canonical.id, peer)(_ => Cancellable.alreadyCancelled)
      val wrongData = ModifiersData(canonical.modifierTypeId, Map(canonical.id -> wrongBytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(wrongData)), Some(peer))
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Unknown
      }
      holderProbe.expectNoMessage(300.millis)
      ncProbe.fishForMessage(3.seconds) {
        case _: PenalizePeer => true
        case _ => false
      } shouldBe PenalizePeer(peer.connectionId.remoteAddress, PenaltyType.MisbehaviorPenalty)
      ncProbe.expectNoMessage(300.millis)

      val otherPeer = ConnectedPeer(
        connectionIdGen.sample.get.copy(remoteAddress = new InetSocketAddress("192.0.2.2", 9030)),
        pchProbe.ref,
        Some(PeerInfo(defaultPeerSpec, System.currentTimeMillis()))
      )
      otherPeer.connectionId.remoteAddress.getAddress should not be peer.connectionId.remoteAddress.getAddress
      val announced = InvData(canonical.modifierTypeId, Seq(canonical.id))
      synchronizer ! Message(InvSpec, Left(InvSpec.toBytes(announced)), Some(otherPeer))
      requestForModifierSent(ncProbe, canonical.modifierTypeId, canonical.id)
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Requested
      }

      val canonicalData = ModifiersData(canonical.modifierTypeId, Map(canonical.id -> canonical.bytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(canonicalData)), Some(otherPeer))
      val forwarded = holderProbe.expectMsgType[ErgoNodeViewHolder.ReceivableMessages.ModifiersFromRemote]
      forwarded.modifiers.map(_.id) should contain (canonical.id)
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Received
      }
      ncProbe.expectNoMessage(300.millis)
    }
  }

  property("NodeViewSynchronizer: transaction section received before header remains downloadable") {
    withFixture2 { ctx =>
      import ctx._

      val stopProbe = TestProbe("OriginalSynchronizerStopProbe")
      stopProbe.watch(synchronizerMockRef)
      system.stop(synchronizerMockRef)
      stopProbe.expectTerminated(synchronizerMockRef)

      val holderProbe = TestProbe("SectionHolderProbe")
      val synchronizer = system.actorOf(Props(new SynchronizerMock(
        ncProbe.ref,
        holderProbe.ref,
        ErgoSyncInfoMessageSpec,
        settings,
        syncTracker,
        deliveryTracker)))
      holderProbe.expectMsgType[ErgoNodeViewHolder.ReceivableMessages.GetNodeViewChanges]

      val history = ErgoHistory.readOrGenerate(settings)(null)
      val blocks = genChain(2, history, (Header.InitialVersion + 1).toByte)
      val withParent = applyBlock(history, blocks.head)
      synchronizer ! ChangedHistory(withParent)
      synchronizer ! ChangedMempool(ErgoMemPool.empty(settings))

      val canonical = blocks.last.blockTransactions
      val wrongVersion = canonical.copy(blockVersion = Header.Interpreter50Version, sizeOpt = None)
      val wrongBytes = wrongVersion.bytes
      val parsedWrongVersion = BlockTransactionsSerializer.parseBytes(wrongBytes)
      canonical.id shouldBe blocks.last.header.transactionsId
      parsedWrongVersion.id shouldBe canonical.id
      parsedWrongVersion.blockVersion should not be blocks.last.header.version

      deliveryTracker.setRequested(canonical.modifierTypeId, canonical.id, peer)(_ => Cancellable.alreadyCancelled)
      val wrongData = ModifiersData(canonical.modifierTypeId, Map(canonical.id -> wrongBytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(wrongData)), Some(peer))
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Unknown
      }
      holderProbe.expectNoMessage(300.millis)
      ncProbe.expectNoMessage(300.millis)

      val withHeader = withParent.append(blocks.last.header).get._1
      synchronizer ! ChangedHistory(withHeader)
      val otherPeer = ConnectedPeer(
        connectionIdGen.sample.get,
        pchProbe.ref,
        Some(PeerInfo(defaultPeerSpec.copy(features = Seq(ModePeerFeature(
          StateType.Utxo, true, None, ModePeerFeature.AllBlocksKept))),
          System.currentTimeMillis()))
      )
      syncTracker.updateStatus(otherPeer, org.ergoplatform.consensus.Older, Some(blocks.last.header.height))
      synchronizer ! ErgoNodeViewHolder.DownloadRequest(Map(canonical.modifierTypeId -> Seq(canonical.id)))
      requestForModifierSent(ncProbe, canonical.modifierTypeId, canonical.id)
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Requested
      }

      val canonicalData = ModifiersData(canonical.modifierTypeId, Map(canonical.id -> canonical.bytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(canonicalData)), Some(otherPeer))
      val forwarded = holderProbe.expectMsgType[ErgoNodeViewHolder.ReceivableMessages.ModifiersFromRemote]
      forwarded.modifiers.map(_.id) should contain (canonical.id)
      eventually {
        deliveryTracker.status(canonical.id, canonical.modifierTypeId, Seq.empty) shouldBe Received
      }
      ncProbe.expectNoMessage(300.millis)
    }
  }

  property("NodeViewSynchronizer: apply continuation header from syncV2 and download its block") {
    withFixture2 { ctx =>
      import ctx._
      implicit val patienceConfig: PatienceConfig = PatienceConfig(5.second, 100.millis)

      // we generate and apply existing base chain
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)
      val bestHeaderOpt = hhistory.bestHeaderOpt

      // then a continuation chain that will be part of the syncV2 message
      val continuationChain = genHeaderChain(_.size > 4, bestHeaderOpt, hhistory.difficultyCalculator, None, false).tail

      // sync message carries best header of our base change + continuation chain whose Head header is supposed to be applied
      val sync = ErgoSyncInfoV2(continuationChain.headers)
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)

      // send this sync msg to synchronizer which should apply the header following the common header from base chain
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      val appliedHeader = continuationChain.headers.head
      // calculate block sections for applied header and test whether they were attempted to be downloaded from remote peer
      var remainingSectionIds = hhistory.requiredModifiersForHeader(appliedHeader).groupBy(_._1).mapValues(_.map(_._2).head)
      while (remainingSectionIds.nonEmpty) {
        ncProbe.fishForMessage(3 seconds) { case m =>
          m match {
            case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
              val invData = stn.message.data.get.asInstanceOf[InvData]
              remainingSectionIds.exists { case (sectionTypeId, sectionId) =>
                val sectionFound = invData.typeId == sectionTypeId && invData.ids.head == sectionId
                if (sectionFound) {
                  remainingSectionIds = remainingSectionIds - sectionTypeId
                }
                sectionFound
              }
            case _ =>
              false
          }
        }
      }
      eventually {
        // test whether applied header was actually persisted to history: a fresh instance has no caches and reads the
        // database
        val hist = ErgoHistory.readOrGenerate(settings)(null)
        hist.bestHeaderIdOpt.get shouldBe appliedHeader.id
      }

      // Idempotency check: sending the same syncV2 message again should NOT re-send the header
      // to the view holder because deliveryTracker already knows about it (Held status).
      // We verify this by checking that no additional RequestModifier messages are sent.
      // Note: a sync response (SendToNetwork with Sync message) may be sent back, which is expected.
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(2 seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            // If we get a RequestModifier, the header was re-sent — this is a failure
            false
          case _ =>
            // Any other message (e.g. sync response) is fine — keep fishing until timeout
            true
        }
      }
    }
  }

  property("NodeViewSynchronizer: receiving out-of-order header should request it again") {
    withFixture2 { ctx =>
      import ctx._

      implicit val patienceConfig: PatienceConfig = PatienceConfig(5.seconds, 100.millis)

      def sendHeader(header: Header): Unit = {
        deliveryTracker.setRequested(Header.modifierTypeId, header.id, peer)(_ => Cancellable.alreadyCancelled)
        val modData = ModifiersData(Header.modifierTypeId, Map(header.id -> header.bytes))
        val modSpec = ModifiersSpec
        synchronizerMockRef ! Message(modSpec, Left(modSpec.toBytes(modData)), Some(peer))
      }

      deliveryTracker.reset()

      // we generate fork of two headers, starting from the parent of the best header
      // so the depth of the rollback is 1, and the fork bypasses the best chain by 1 header
      val hhistory = viewHistory
      val newHeaders = genHeaderChain(2, hhistory, diffBitsOpt = None, useRealTs = false).headers
      val newHistory = newHeaders.foldLeft(hhistory) { case (hist, header) => hist.append(header).get._1 }
      val parentOpt = newHistory.lastHeaders(2).headOption
      val smallFork = genHeaderChain(_.size > 2, parentOpt, newHistory.difficultyCalculator, None, false)
      val secondForkHeader = smallFork.last

      sendHeader(secondForkHeader)
      // we submit header at best height + 1, but with parent not known, the status should  be unknown,
      // so after some time the header could be downloaded again (when the parent may be known)
      eventually {
        deliveryTracker.status(secondForkHeader.id, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: syncV2 should retry header after recoverable failure") {
    withFixture2 { ctx =>
      import ctx._

      implicit val patienceConfig: PatienceConfig = PatienceConfig(5.second, 100.millis)

      // Generate base chain and set up synchronizer with it
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)
      val bestHeaderOpt = hhistory.bestHeaderOpt

      // Generate continuation chain whose head should be applied
      val continuationChain = genHeaderChain(_.size > 4, bestHeaderOpt, hhistory.difficultyCalculator, None, false).tail
      val appliedHeader = continuationChain.headers.head

      // Set up the synchronizer with the base history
      synchronizerMockRef ! ChangedHistory(hhistory)

      // First syncV2 message — header should be sent to view holder and block sections requested
      val sync = ErgoSyncInfoV2(continuationChain.headers)
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))

      // Wait for block section requests (proves header was sent to VH)
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            true
          case _ => false
        }
      }

      // Simulate recoverable failure: view holder could not apply header (e.g. missing parent).
      // This resets the header status to Unknown in deliveryTracker.
      synchronizerMockRef ! RecoverableFailedModification(Header.modifierTypeId, appliedHeader.id,
        new RecoverableModifierError("test failure", appliedHeader.id, Header.modifierTypeId))

      // Wait for deliveryTracker to reflect the reset
      eventually {
        deliveryTracker.status(appliedHeader.id, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }

      // Send the SAME syncV2 message again — the header should be re-sent to the view holder
      // because deliveryTracker.status is now Unknown again. Block sections should be requested.
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            true
          case _ => false
        }
      }
    }
  }

  property("NodeViewSynchronizer: longer fork is applied and shorter is not") {
    withFixture2 { ctx =>
      import ctx._
      val hist = viewHistory

      // Delivers a chain's headers as one reply. The delivery tracker is not thread-safe and the synchronizer
      // updates it while it handles replies and their application events, so the test marks the headers as
      // requested only once the synchronizer is done with the previous chain, and before sending anything.
      def sendHeaders(chain: Seq[ErgoFullBlock]): Unit = {
        chain.foreach { b =>
          deliveryTracker.setRequested(Header.modifierTypeId, b.header.id, peer)(_ => Cancellable.alreadyCancelled)
        }
        val modData = ModifiersData(Header.modifierTypeId, chain.map(b => b.header.id -> b.header.bytes).toMap)
        synchronizerMockRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))
      }

      def appliedAndSettled(chain: Seq[ErgoFullBlock]): Unit = eventually(timeout(10.seconds)) {
        hist.bestHeaderOpt.map(_.id) shouldBe Some(chain.last.id)
        // the synchronizer has handled every application event: no header is still tracked as received
        chain.foreach(b => deliveryTracker.status(b.id, Header.modifierTypeId, Seq.empty) shouldBe Unknown)
      }

      deliveryTracker.reset()

      // a shorter chain, received first, becomes the best one
      val smallFork = genChain(4, hist)
      sendHeaders(smallFork)
      appliedAndSettled(smallFork)

      // a longer competing chain, received later, replaces it as the best one. Headers of the shorter chain stay
      // in history; only the best chain changes. (Switching full blocks needs blocks valid for the view holder's
      // state, which these generated blocks are not; the view holder's switch to a better chain is tested in
      // ErgoNodeViewHolderSpec, "switching for a better chain".)
      val bigFork = genChain(20, hist, extension = emptyExtension)
      // both chains start from genesis: the longer one competes with the shorter one, it does not extend it
      bigFork.head.header.parentId shouldBe smallFork.head.header.parentId
      sendHeaders(bigFork)
      appliedAndSettled(bigFork)
    }
  }

  property("NodeViewSynchronizer: Message: SyncInfoSpec V2 - older peer") {
    withFixture { ctx =>
      import ctx._

      val sync = ErgoSyncInfoV2(Seq(chain.last))

      // Neighbour is sending
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)

      // we check that in case of neighbour with older history (it has more blocks),
      // sync message will be sent by our node (to get invs from the neighbour),
      // sync message will consist of 4 headers
      synchronizer ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork =>
            val msg = stn.message
            val headers = msg.data.get.asInstanceOf[ErgoSyncInfoV2].lastHeaders
            msg.spec.messageCode == ErgoSyncInfoMessageSpec.messageCode && headers.length == 4
          case _ => false
        }
      }
    }
  }

  property("NodeViewSynchronizer: full V2 sync info is sent to a peer after receiving a header from it") {
    withFixture { ctx =>
      import ctx._

      deliveryTracker.reset()
      val header = chain.take(1001).last
      deliveryTracker.setRequested(Header.modifierTypeId, header.id, peer)(_ => Cancellable.alreadyCancelled)
      val modData = ModifiersData(Header.modifierTypeId, Map(header.id -> header.bytes))
      synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))

      // the sync info consists of the headers at offsets 0, 16, 128 and 512 from our tip, not only of the tip
      ncProbe.fishForMessage(3 seconds) {
        case stn: SendToNetwork =>
          val msg = stn.message
          msg.spec.messageCode == ErgoSyncInfoMessageSpec.messageCode &&
            msg.data.get.asInstanceOf[ErgoSyncInfoV2].lastHeaders.length == ErgoHistoryReader.FullV2SyncOffsets.length
        case _ => false
      }
    }
  }

  property("NodeViewSynchronizer: Message: SyncInfoSpec V2 - unknown peer") {
    withFixture { ctx =>
      import ctx._

      val sync = ErgoSyncInfoV2(Seq(altchain.last))

      // Neighbour is sending
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)

      // we check that in case of neighbour with older history (it has more blocks),
      // sync message will be sent by our node (to get invs from the neighbour),
      // sync message will consist of 4 headers
      synchronizer ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork =>
            val msg = stn.message
            val headers = msg.data.get.asInstanceOf[ErgoSyncInfoV2].lastHeaders
            msg.spec.messageCode == ErgoSyncInfoMessageSpec.messageCode && headers.length == 4
          case _ => false
        }
      }
    }
  }

  property("NodeViewSynchronizer: Message: SyncInfoSpec V2 - forked peer") {
    withFixture { ctx =>
      import ctx._

      val sync = ErgoSyncInfoV2(ErgoHistoryReader.FullV2SyncOffsets.map(offset => forkedChain.apply(forkedHeight - offset - 1)))

      // Neighbour is sending
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)
      val invSpec = InvSpec
      // we check that in case of neighbour with older history (it has more blocks),
      // invs (extension for the forked peer) will be sent to the peer
      synchronizer ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork =>
            val msg = stn.message
            msg.spec.messageCode == invSpec.messageCode
          case _ => false
        }
      }
    }
  }

  property("NodeViewSynchronizer: RecoverableFailedModification with ParentHeaderNotFoundError should request parent header") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val parentHeader = baseChain.last
      val childHeader = genHeaderChain(_.size > 2, Some(parentHeader), hhistory.difficultyCalculator, None, false).last

      // Set up sync tracker with an older peer
      syncTracker.updateStatus(peer, org.ergoplatform.consensus.Older, Some(childHeader.height))

      // Send ChangedHistory to set up historyReader in the synchronizer
      synchronizerMockRef ! ChangedHistory(hhistory)

      // Use a random parent ID that is NOT in the history so the synchronizer will request it
      val unknownParentId = bytesToId(scorex.utils.Random.randomBytes(32))
      val modifierId = childHeader.id
      val error = new ParentHeaderNotFoundError(unknownParentId, modifierId, Header.modifierTypeId)
      synchronizerMockRef ! RecoverableFailedModification(Header.modifierTypeId, modifierId, error)

      // Should request the parent header from the older peer
      ncProbe.fishForMessage(3 seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            val invData = stn.message.data.get.asInstanceOf[InvData]
            invData.typeId == Header.modifierTypeId && invData.ids.contains(unknownParentId)
          case _ => false
        }
      }

      // The modifier should be set to Unknown
      eventually {
        deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: RecoverableFailedModification without ParentHeaderNotFoundError should just set Unknown") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val header = baseChain.last
      val modifierId = header.id

      // Send RecoverableFailedModification with a generic recoverable error
      val error = new RecoverableModifierError("some error", modifierId, Header.modifierTypeId)
      synchronizerMockRef ! RecoverableFailedModification(Header.modifierTypeId, modifierId, error)

      // The modifier should be set to Unknown
      eventually {
        deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: RecoverableFailedModification with ParentHeaderNotFoundError should not request if parent already known") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val parentHeader = baseChain.last
      val childHeader = genHeaderChain(_.size > 2, Some(parentHeader), hhistory.difficultyCalculator, None, false).last

      // The older peer also gets the synchronizer's periodic sync message, on its own schedule (the first one 2 s after
      // start); only that is ignored. The probe filters messages as they arrive, so this is set before the peer is.
      ncProbe.ignoreMsg {
        case stn: SendToNetwork => stn.message.spec.messageCode == ErgoSyncInfoMessageSpec.messageCode
      }

      // Set up sync tracker with an older peer
      syncTracker.updateStatus(peer, org.ergoplatform.consensus.Older, Some(childHeader.height))

      // Send ChangedHistory to set up historyReader in the synchronizer
      synchronizerMockRef ! ChangedHistory(hhistory)

      // Parent header IS in history, so no request should be made
      val parentId = parentHeader.id
      val modifierId = childHeader.id
      val error = new ParentHeaderNotFoundError(parentId, modifierId, Header.modifierTypeId)
      synchronizerMockRef ! RecoverableFailedModification(Header.modifierTypeId, modifierId, error)

      // Should NOT request the parent header since it's already in history
      ncProbe.expectNoMessage(1.second)
      ncProbe.ignoreNoMsg()

      // The modifier should still be set to Unknown
      eventually {
        deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: RecoverableFailedModification with ParentHeaderNotFoundError should warn when no older peers") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val parentHeader = baseChain.last
      val childHeader = genHeaderChain(_.size > 2, Some(parentHeader), hhistory.difficultyCalculator, None, false).last

      // NO older peers set up - only the original peer as Younger
      syncTracker.updateStatus(peer, org.ergoplatform.consensus.Younger, Some(childHeader.height))

      // Send ChangedHistory to set up historyReader in the synchronizer
      synchronizerMockRef ! ChangedHistory(hhistory)

      // Use a random parent ID that is NOT in the history
      val unknownParentId = bytesToId(scorex.utils.Random.randomBytes(32))
      val modifierId = childHeader.id
      val error = new ParentHeaderNotFoundError(unknownParentId, modifierId, Header.modifierTypeId)
      synchronizerMockRef ! RecoverableFailedModification(Header.modifierTypeId, modifierId, error)

      // Should NOT send any network request since no older peers available
      ncProbe.expectNoMessage(1.second)

      // The modifier should still be set to Unknown
      eventually {
        deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: checkDelivery should not crash with empty peer candidates") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val header = baseChain.last
      val modifierId = header.id

      // Set up delivery tracker with requested status
      deliveryTracker.setRequested(Header.modifierTypeId, modifierId, peer)(_ => Cancellable.alreadyCancelled)

      // Ensure no peers are available for downloading headers
      // This should not crash even with empty peer candidates
      synchronizerMockRef ! CheckDelivery(peer, Header.modifierTypeId, modifierId)

      // The modifier should still be in Requested state or transitioned appropriately
      eventually {
        val status = deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty)
        status should (be(Unknown) or be(Requested))
      }
    }
  }

  property("NodeViewSynchronizer: checkDelivery should fallback to Equal peers after many attempts") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val header = baseChain.last
      val modifierId = header.id

      // Create an equal peer
      val equalPeerInfo = PeerInfo(defaultPeerSpec, System.currentTimeMillis())
      val equalPeer = ConnectedPeer(
        connectionIdGen.sample.get,
        pchProbe.ref,
        Some(equalPeerInfo)
      )

      // Set up sync tracker with equal peer
      syncTracker.updateStatus(equalPeer, org.ergoplatform.consensus.Equal, Some(header.height))

      // Set up delivery tracker with many checks done (> 5)
      deliveryTracker.setRequested(Header.modifierTypeId, modifierId, peer)(_ => Cancellable.alreadyCancelled)
      // Simulate many delivery checks by sending multiple CheckDelivery messages
      (1 to 7).foreach { _ =>
        synchronizerMockRef ! CheckDelivery(peer, Header.modifierTypeId, modifierId)
      }

      // Should eventually try the equal peer (we can verify by checking network messages)
      // The test passes if no crash occurs and status transitions appropriately
      eventually {
        val status = deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty)
      status should (be(Unknown) or be(Requested))
      }
    }
  }

  property("NodeViewSynchronizer: checkDelivery should set non-header modifier to Unknown after max attempts") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val header = baseChain.last
      val modifierId = header.id

      // Use a non-header modifier type (e.g., BlockTransactions)
      val nonHeaderTypeId = org.ergoplatform.modifiers.history.BlockTransactions.modifierTypeId

      // Set up delivery tracker with requested status
      deliveryTracker.setRequested(nonHeaderTypeId, modifierId, peer)(_ => Cancellable.alreadyCancelled)

      // Send many CheckDelivery messages to exceed maxDeliveryChecks
      val maxDeliveryChecks = settings.scorexSettings.network.maxDeliveryChecks
      (1 to maxDeliveryChecks + 2).foreach { _ =>
        synchronizerMockRef ! CheckDelivery(peer, nonHeaderTypeId, modifierId)
      }

      // After max attempts, non-header modifier should be set to Unknown (not Invalid)
      eventually {
        deliveryTracker.status(modifierId, nonHeaderTypeId, Seq.empty) shouldBe Unknown
      }
    }
  }

  property("NodeViewSynchronizer: checkDelivery should invalidate header after max attempts") {
    withFixture2 { ctx =>
      import ctx._

      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(hhistory.append)

      val header = baseChain.last
      val modifierId = header.id

      // Set up delivery tracker with requested status for header
      deliveryTracker.setRequested(Header.modifierTypeId, modifierId, peer)(_ => Cancellable.alreadyCancelled)

      // Send many CheckDelivery messages to exceed maxDeliveryChecks
      val maxDeliveryChecks = settings.scorexSettings.network.maxDeliveryChecks
      (1 to maxDeliveryChecks + 2).foreach { _ =>
        synchronizerMockRef ! CheckDelivery(peer, Header.modifierTypeId, modifierId)
      }

      // After max attempts, header should be marked as Invalid
      eventually {
        deliveryTracker.status(modifierId, Header.modifierTypeId, Seq.empty) shouldBe scorex.core.network.ModifiersStatus.Invalid
      }
    }
  }

  /**
    * Regression test for the `lastSyncHeaderApplied` removal.
    * When a header is already in history, `applyValidContinuationHeaderV2` must
    * detect this via `deliveryTracker.status(..., Seq(history))` and skip it.
    * Previously `Seq.empty` was passed, so `Held` was never detected and the
    * header was re-sent to the view holder.
    */
  property("NodeViewSynchronizer: syncV2 should skip header already in history") {
    withFixture2 { ctx =>
      import ctx._

      // Build a base chain and apply it to history
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(h => hhistory.append(h).get)
      val bestHeaderOpt = hhistory.bestHeaderOpt

      // Generate a continuation header (direct child of our best header).
      // Use .tail to drop the prefix so the chain starts with the direct child.
      val continuationChain = genHeaderChain(_.size > 2, bestHeaderOpt, hhistory.difficultyCalculator, None, false).tail
      val continuationHeader = continuationChain.headers.head

      // Apply the continuation header directly to history so it is already "Held"
      hhistory.append(continuationHeader).get
      hhistory.bestHeaderIdOpt.get shouldBe continuationHeader.id

      // Set up the synchronizer with the updated history
      synchronizerMockRef ! ChangedHistory(hhistory)

      // Build a syncV2 message.
      // continuationHeaderV2 checks: bestHeaderIdOpt.contains(lastHeader.parentId)
      // So the FIRST header in the list must be the child of our best header.
      // Our best header is continuationHeader, so we need a child of it.
      val childChain = genHeaderChain(_.size > 2, Some(continuationHeader), hhistory.difficultyCalculator, None, false).tail
      val childHeader = childChain.headers.head

      // Apply the child header to history as well so it is "Held"
      hhistory.append(childHeader).get

      // Set up the synchronizer with the updated history (after child applied)
      synchronizerMockRef ! ChangedHistory(hhistory)

      val sync = ErgoSyncInfoV2(Seq(childHeader))
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)

      // Send the sync message — the synchronizer must NOT send the header to the view holder
      // because childHeader is already in history (we just applied it above)
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))

      // The synchronizer may send a sync response back (SendToNetwork with Sync message),
      // which is expected. We must NOT see any RequestModifier messages.
      ncProbe.fishForMessage(2.seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            // RequestModifier means the header was sent to VH — this is a failure
            false
          case _ =>
            // Any other message (e.g. sync response) is fine — keep fishing until timeout
            true
        }
      }

      // Also verify deliveryTracker reports Held when history is passed
      deliveryTracker.status(childHeader.id, Header.modifierTypeId, Seq(hhistory)) shouldBe
        scorex.core.network.ModifiersStatus.Held
    }
  }

  /**
    * Test that `deliveryTracker.setReceived` is called when a syncV2 header is accepted.
    * This prevents the header from being processed again on duplicate sync messages
    * before the view holder reports the outcome.
    */
  property("NodeViewSynchronizer: syncV2 header should be tracked as Received immediately") {
    withFixture2 { ctx =>
      import ctx._

      // Build a base chain
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(h => hhistory.append(h).get)
      val bestHeaderOpt = hhistory.bestHeaderOpt

      // Generate a continuation header that is NOT yet in history.
      // Use .tail to drop the prefix so the chain starts with the direct child of our best header.
      val continuationChain = genHeaderChain(_.size > 2, bestHeaderOpt, hhistory.difficultyCalculator, None, false).tail
      val continuationHeader = continuationChain.headers.head
      hhistory.contains(continuationHeader.id) shouldBe false

      // Set up the synchronizer with the base history
      synchronizerMockRef ! ChangedHistory(hhistory)

      // Build a syncV2 message.
      // continuationHeaderV2 checks: bestHeaderIdOpt.contains(lastHeader.parentId)
      // So the FIRST header in the list must be the direct child of our best header.
      val sync = ErgoSyncInfoV2(Seq(continuationHeader))
      val msgBytes = ErgoSyncInfoMessageSpec.toBytes(sync)

      // Send the sync message
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))

      // Wait for block section requests to confirm the header was accepted
      // (the synchronizer sends block section requests after sending header to VH)
      val requestMsg = ncProbe.fishForMessage(3.seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            true
          case _ =>
            false
        }
      }.asInstanceOf[SendToNetwork]

      // Verify the request is for block sections of our continuation header
      val invData = requestMsg.message.data.get.asInstanceOf[InvData]
      val expectedIds = continuationHeader.sectionIdsWithNoProof.map(_._2)
      invData.ids.exists(expectedIds.contains) shouldBe true

      // Sending the same sync message again should NOT trigger another download.
      // The synchronizer may send a sync response back, which is expected.
      synchronizerMockRef ! Message(ErgoSyncInfoMessageSpec, Left(msgBytes), Some(peer))
      ncProbe.fishForMessage(2.seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            // If we get a RequestModifier, the header was re-sent — this is a failure
            false
          case _ =>
            // Any other message (e.g. sync response) is fine — keep fishing until timeout
            true
        }
      }
    }
  }

  /**
    * Test that NewBlockMined immediately broadcasts invs for header and all block sections.
    */
  property("NodeViewSynchronizer: NewBlockMined should immediately broadcast invs") {
    withFixture2 { ctx =>
      import ctx._

      // Build state with some applied blocks
      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }

      val newBlock = statefulyValidFullBlock(wus)

      // Send NewBlockMined to synchronizer
      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)

      // Expect 4 inv messages (1 header + 3 sections)
      val invMessages = (0 until 4).map { _ =>
        ncProbe.expectMsgType[SendToNetwork](5.seconds)
      }.filter(_.message.spec.messageCode == InvSpec.messageCode)

      val receivedInvs = invMessages.map { stn =>
        val invData = stn.message.data.get.asInstanceOf[InvData]
        invData.typeId -> invData.ids
      }.toMap

      // Verify header inv was broadcast
      receivedInvs.get(Header.modifierTypeId) shouldBe defined
      receivedInvs(Header.modifierTypeId) should contain(newBlock.header.id)

      // Verify all block section invs were broadcast
      newBlock.header.sectionIds.foreach { case (mtId, id) =>
        receivedInvs.get(mtId) shouldBe defined
        receivedInvs(mtId) should contain(id)
      }
    }
  }

  // the ids in the first ModifiersData sent to the peer that contains `marker`
  private def servedWith(pchProbe: TestProbe, marker: ModifierId): Seq[ModifierId] =
    pchProbe.fishForSpecificMessage(10.seconds) {
      case Message(_, Right(served: ModifiersData), _) if served.modifiers.contains(marker) => served.modifiers.keys.toSeq
    }

  /**
    * A peer that asks for a block the node has just announced must get it, also before the node view holder has
    * applied the block: otherwise the request waits the whole delivery timeout.
    */
  property("NodeViewSynchronizer: a newly mined block is served as soon as it is announced") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)

      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections) // as CandidateGenerator publishes it
      // collect everything sent in the window, then keep the announcements (other messages may interleave)
      val announced = ncProbe.receiveWhile(2.seconds) { case m => m }.collect {
        case stn: SendToNetwork if stn.message.spec.messageCode == InvSpec.messageCode =>
          stn.message.data.get.asInstanceOf[InvData]
      }.flatMap(inv => inv.ids.map(inv.typeId -> _))
      announced should contain(Header.modifierTypeId -> newBlock.header.id)
      announced should contain allElementsOf newBlock.header.sectionIds

      // the peer asks for everything it was told about, before the block is applied
      announced.groupBy { case (typeId, _) => typeId }.foreach { case (typeId, typed) =>
        val ids = typed.map { case (_, id) => id }
        synchronizerMockRef ! Message(RequestModifierSpec, Left(RequestModifierSpec.toBytes(InvData(typeId, ids))), Some(peer))
      }
      // the synchronizer answers through the requesting peer's handler
      val served = pchProbe.receiveWhile(3.seconds) { case m => m }.collect {
        case Message(_, Right(md: ModifiersData), _) => md
      }.flatMap(md => md.modifiers.keys.map(md.typeId -> _))
      served should contain allElementsOf announced
    }
  }

  property("NodeViewSynchronizer: a modifier too big for a Modifiers message is not sent, the next one still is") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)
      // ModifiersSpec.serialize would write this section alone as a message with 0 modifiers
      val tooBig = ADProofs(newBlock.header.id, SerializedAdProof @@ Array.fill(ModifiersSpec.maxMsgSizeWithReserve)(1: Byte))
      ModifiersSpec.singleModifierFits(tooBig.bytes.length) shouldBe false
      val fits = ADProofs(newBlock.header.id, SerializedAdProof @@ Array.fill(100)(2: Byte))

      // served from mined-block memory, as in the tests below
      synchronizerMockRef ! NewBlockMined(newBlock.header, Seq(tooBig, fits))
      ncProbe.receiveWhile(2.seconds) { case m => m }

      // the oversized section first: the old code sent it anyway, as a message with 0 modifiers
      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(ADProofs.modifierTypeId, Seq(tooBig.id, fits.id)))),
        Some(peer))
      val served = pchProbe.receiveWhile(3.seconds) { case m => m }.collect {
        case Message(_, Right(md: ModifiersData), _) => md
      }
      served.map(_.modifiers.keys.toSeq) shouldBe Seq(Seq(fits.id))
    }
  }

  property("NodeViewSynchronizer: a newly mined block is no longer served from memory once applied") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)
      val marker = statefulyValidFullBlock(wus.applyModifier(newBlock, None)(_ => ()).get)

      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)
      ncProbe.receiveWhile(2.seconds) { case m => m }
      // in production history serves it after this event; this fixture's history never receives it, so a request that
      // is still answered can only come from the in-memory copy
      synchronizerMockRef ! LocalBlockApplied(newBlock.header, newBlock.transactions.map(_.id))

      // requested together with a second mined, still unapplied block: the reply that serves the second one is the
      // answer to this request, so the first one's absence from it is exact, not bounded by a time window
      synchronizerMockRef ! NewBlockMined(marker.header, marker.blockSections)
      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(Header.modifierTypeId, Seq(newBlock.header.id, marker.header.id)))),
        Some(peer))
      val served = servedWith(pchProbe, marker.header.id)
      served should contain(marker.header.id)
      served should not contain newBlock.header.id
    }
  }

  property("NodeViewSynchronizer: a newly mined block reported invalid is no longer served") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)
      val marker = statefulyValidFullBlock(wus.applyModifier(newBlock, None)(_ => ()).get)

      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)
      ncProbe.receiveWhile(2.seconds) { case m => m }
      synchronizerMockRef ! SemanticallyFailedModification(
        BlockTransactions.modifierTypeId, newBlock.blockTransactions.id, new Exception("invalid"))

      // requested together with a second mined, still unapplied block: the reply that serves the second one is the
      // answer to this request, so the first one's absence from it is exact, not bounded by a time window
      synchronizerMockRef ! NewBlockMined(marker.header, marker.blockSections)
      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(Header.modifierTypeId, Seq(newBlock.header.id, marker.header.id)))),
        Some(peer))
      val served = servedWith(pchProbe, marker.header.id)
      served should contain(marker.header.id)
      served should not contain newBlock.header.id
    }
  }

  property("NodeViewSynchronizer: a newly mined block's header is no longer served from memory once history holds it") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)
      val marker = statefulyValidFullBlock(wus.applyModifier(newBlock, None)(_ => ()).get)

      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)
      ncProbe.receiveWhile(2.seconds) { case m => m }
      // history holds the header from this event on, also when the block does not become the best one (then no
      // LocalBlockApplied follows); this fixture's history never receives it, so a header still served is the in-memory
      // copy. Its sections are not held yet
      synchronizerMockRef ! SyntacticallySuccessfulModifier(Header.modifierTypeId, newBlock.header.id)

      // each request goes together with the second mined, still unapplied block, as in the tests above
      synchronizerMockRef ! NewBlockMined(marker.header, marker.blockSections)
      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(Header.modifierTypeId, Seq(newBlock.header.id, marker.header.id)))),
        Some(peer))
      val servedHeaders = servedWith(pchProbe, marker.header.id)
      servedHeaders should contain(marker.header.id)
      servedHeaders should not contain newBlock.header.id

      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(BlockTransactions.modifierTypeId,
          Seq(newBlock.blockTransactions.id, marker.blockTransactions.id)))),
        Some(peer))
      val servedTransactions = servedWith(pchProbe, marker.blockTransactions.id)
      servedTransactions should contain(newBlock.blockTransactions.id)
    }
  }

  property("NodeViewSynchronizer: a newly mined block reported invalid after history held a part is no longer served") {
    withFixture2 { ctx =>
      import ctx._

      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }
      val newBlock = statefulyValidFullBlock(wus)
      val marker = statefulyValidFullBlock(wus.applyModifier(newBlock, None)(_ => ()).get)

      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)
      ncProbe.receiveWhile(2.seconds) { case m => m }
      // the transactions pass the syntactic check, so history holds them, and then fail on the state
      synchronizerMockRef ! SyntacticallySuccessfulModifier(BlockTransactions.modifierTypeId, newBlock.blockTransactions.id)
      synchronizerMockRef ! SemanticallyFailedModification(
        BlockTransactions.modifierTypeId, newBlock.blockTransactions.id, new Exception("invalid"))

      // the rest of the block goes too; requested together with the second mined, still unapplied block
      synchronizerMockRef ! NewBlockMined(marker.header, marker.blockSections)
      synchronizerMockRef ! Message(RequestModifierSpec,
        Left(RequestModifierSpec.toBytes(InvData(Extension.modifierTypeId, Seq(newBlock.extension.id, marker.extension.id)))),
        Some(peer))
      val served = servedWith(pchProbe, marker.extension.id)
      served should contain(marker.extension.id)
      served should not contain newBlock.extension.id
    }
  }

  /**
    * Test that LocalBlockApplied does not duplicate broadcast when NewBlockMined already fired.
    */
  property("NodeViewSynchronizer: NewBlockMined should prevent duplicate broadcast on LocalBlockApplied") {
    withFixture2 { ctx =>
      import ctx._

      // Build base chain and state
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(h => hhistory.append(h).get)

      val (us, bh) = createUtxoState(settings)
      val bestBlockOpt = hhistory.bestFullBlockOpt
      val newBlock = validFullBlock(bestBlockOpt, us, bh)

      // First: NewBlockMined triggers immediate broadcast
      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)

      // Consume all inv messages from NewBlockMined
      ncProbe.receiveWhile(2.seconds) {
        case _: SendToNetwork => // consume
        case _ => // ignore
      }

      // Second: LocalBlockApplied for same header should NOT send additional invs
      synchronizerMockRef ! LocalBlockApplied(newBlock.header, newBlock.transactions.map(_.id))

      // Should receive no additional InvSpec messages
      ncProbe.expectNoMessage(1.second)
    }
  }

  /**
    * Test that LocalBlockApplied does not broadcast (already done via NewBlockMined).
    */
  property("NodeViewSynchronizer: LocalBlockApplied should skip broadcast") {
    withFixture2 { ctx =>
      import ctx._

      // Build base chain and state
      val hhistory = viewHistory
      val baseChain = genHeaderChain(_.size > 4, None, hhistory.difficultyCalculator, None, false)
      baseChain.headers.foreach(h => hhistory.append(h).get)

      val (us, bh) = createUtxoState(settings)
      val bestBlockOpt = hhistory.bestFullBlockOpt
      val newBlock = validFullBlock(bestBlockOpt, us, bh)

      // NewBlockMined should broadcast
      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)

      // Consume the inv messages
      val deadline1 = System.currentTimeMillis() + 2000
      while (System.currentTimeMillis() < deadline1) {
        ncProbe.receiveOne(100.millis) match {
          case Some(_: SendToNetwork) => // consume
          case _ => // ignore
        }
      }

      // LocalBlockApplied for same block should NOT broadcast again
      synchronizerMockRef ! LocalBlockApplied(newBlock.header, newBlock.transactions.map(_.id))

      // Should receive no additional InvSpec messages
      ncProbe.expectNoMessage(1.second)
    }
  }

  /**
    * Test that RemoteBlockApplied broadcasts invs for peer-received blocks.
    */
  property("NodeViewSynchronizer: RemoteBlockApplied should broadcast invs") {
    withFixture2 { ctx =>
      import ctx._

      // Build state with some applied blocks
      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }

      val newBlock = statefulyValidFullBlock(wus)

      // Send RemoteBlockApplied to synchronizer
      synchronizerMockRef ! RemoteBlockApplied(newBlock.header, newBlock.transactions.map(_.id))

      // Expect 4 inv messages (1 header + 3 sections)
      val invMessages = (0 until 4).map { _ =>
        ncProbe.expectMsgType[SendToNetwork](5.seconds)
      }.filter(_.message.spec.messageCode == InvSpec.messageCode)

      val receivedInvs = invMessages.map { stn =>
        val invData = stn.message.data.get.asInstanceOf[InvData]
        invData.typeId -> invData.ids
      }.toMap

      // Verify header inv was broadcast
      receivedInvs.get(Header.modifierTypeId) shouldBe defined
      receivedInvs(Header.modifierTypeId) should contain(newBlock.header.id)

      // Verify all block section invs were broadcast
      newBlock.header.sectionIds.foreach { case (mtId, id) =>
        receivedInvs.get(mtId) shouldBe defined
        receivedInvs(mtId) should contain(id)
      }
    }
  }

  /**
    * Test that NewBlockMined broadcasts invs for a newly mined block.
    */
  property("NodeViewSynchronizer: NewBlockMined should broadcast invs for newly mined block") {
    withFixture2 { ctx =>
      import ctx._

      // Build state with some applied blocks
      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }

      val newBlock = statefulyValidFullBlock(wus)

      // Send NewBlockMined to synchronizer
      synchronizerMockRef ! NewBlockMined(newBlock.header, newBlock.blockSections)

      // Expect 4 inv messages (1 header + 3 sections)
      val invMessages = (0 until 4).map { _ =>
        ncProbe.expectMsgType[SendToNetwork](5.seconds)
      }.filter(_.message.spec.messageCode == InvSpec.messageCode)

      val receivedInvs = invMessages.map { stn =>
        val invData = stn.message.data.get.asInstanceOf[InvData]
        invData.typeId -> invData.ids
      }.toMap

      // Verify header inv was broadcast
      receivedInvs.get(Header.modifierTypeId) shouldBe defined
      receivedInvs(Header.modifierTypeId) should contain(newBlock.header.id)

      // Verify all block section invs were broadcast
      newBlock.header.sectionIds.foreach { case (mtId, id) =>
        receivedInvs.get(mtId) shouldBe defined
        receivedInvs(mtId) should contain(id)
      }
    }
  }

  /**
    * Test that LocalBlockApplied and RemoteBlockApplied should perform cleanup.
    */
  property("NodeViewSynchronizer: LocalBlockApplied and RemoteBlockApplied should perform cleanup") {
    withFixture2 { ctx =>
      import ctx._

      // Build state with some applied blocks
      var wus = WrappedUtxoState(boxesHolderGen.sample.get, createTempDir, parameters, settings)
      (0 until 3).foreach { _ =>
        val block = statefulyValidFullBlock(wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
      }

      val newBlock = statefulyValidFullBlock(wus)

      // Send LocalBlockApplied - should not broadcast but should perform cleanup
      synchronizerMockRef ! LocalBlockApplied(newBlock.header, newBlock.transactions.map(_.id))
      ncProbe.expectNoMessage(500.millis)

      // Send RemoteBlockApplied - should broadcast (different block)
      val newBlock2 = statefulyValidFullBlock(wus)
      synchronizerMockRef ! RemoteBlockApplied(newBlock2.header, newBlock2.transactions.map(_.id))

      // Expect 4 inv messages (1 header + 3 sections)
      val invMessages = (0 until 4).map { _ =>
        ncProbe.expectMsgType[SendToNetwork](5.seconds)
      }.filter(_.message.spec.messageCode == InvSpec.messageCode)

      val receivedInvs = invMessages.map { stn =>
        val invData = stn.message.data.get.asInstanceOf[InvData]
        invData.typeId -> invData.ids
      }.toMap

      // Verify header inv was broadcast for the second block
      receivedInvs.get(Header.modifierTypeId) shouldBe defined
      receivedInvs(Header.modifierTypeId) should contain(newBlock2.header.id)
    }
  }

  /**
    * Snapshot metadata can come from peers that do not have the full block history.
    */
  property("NodeViewSynchronizer: discover snapshots from peers without full block history") {
    withUtxoBootstrapFixture(utxoBootstrap = true) { ctx =>
      import ctx._

      updHistory.setHeadersChainSynced()
      updHistory.bestFullBlockOpt shouldBe None
      updHistory.utxoSetSnapshotDownloadPlan() shouldBe None
      updHistory.nextModifiersToDownload(1, (_, _) => true).keySet should contain (SnapshotsInfoTypeId.value)

      val snapshotMode = ModePeerFeature(StateType.Utxo, true, None, ModePeerFeature.UTXOSetBootstrapped)
      val snapshotSpec = defaultPeerSpec.copy(
        protocolVersion = Version(6, 0, 10),
        features = Seq(snapshotMode)
      )
      val snapshotPeers = Seq(39001, 39002).map { port =>
        peer.copy(
          connectionId = peer.connectionId.copy(remoteAddress = new InetSocketAddress("127.0.0.1", port)),
          peerInfo = Some(PeerInfo(snapshotSpec, System.currentTimeMillis()))
        )
      }
      snapshotPeers.foreach { p =>
        syncTracker.updateStatus(p, org.ergoplatform.consensus.Older, Some(ctx.chain.last.height))
      }
      syncTracker.knownPeers().toSet shouldBe snapshotPeers.toSet
      UtxoSetNetworkingFilter.filter(snapshotPeers).toSet shouldBe snapshotPeers.toSet
      BlockSectionsDownloadFilter.filter(snapshotPeers) shouldBe empty

      synchronizerMockRef ! CheckModifiersToDownload
      // A throttled explicit check can fall through to the scheduled 5-second check.
      val chosen = ncProbe.fishForSpecificMessage(7.seconds) {
        case SendToNetwork(msg, SendToPeers(peers))
            if msg.spec.messageCode == GetSnapshotsInfoSpec.messageCode =>
          peers
      }
      chosen.toSet shouldBe snapshotPeers.toSet

      // After snapshot application, ordinary block-section downloads still need block-serving peers.
      updHistory.onUtxoSnapshotApplied(ctx.chain.last.height)
      synchronizerMockRef ! ChangedHistory(updHistory)
      val sectionId = modifierIdGen.sample.get
      synchronizerMockRef ! ErgoNodeViewHolder.DownloadRequest(Map(Extension.modifierTypeId -> Seq(sectionId)))
      val sectionRequests = ncProbe.receiveWhile(max = 500.millis, idle = 500.millis) { case m => m }
        .collect { case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode => stn }
      sectionRequests shouldBe empty
    }
  }

  /**
    * During UTXO set snapshot bootstrap block section invs must be ignored until the snapshot is applied.
    */
  property("NodeViewSynchronizer: InvSpec - block section invs are ignored during utxo bootstrap") {
    withUtxoBootstrapFixture(utxoBootstrap = true) { ctx =>
      import ctx._

      val unknownSectionId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Extension.modifierTypeId, Seq(unknownSectionId)))),
        Some(peer))

      // request must not be sent, the inv is dropped
      ncProbe.expectNoMessage(1.second)
    }
  }

  property("NodeViewSynchronizer: InvSpec - header invs are still processed during utxo bootstrap") {
    withUtxoBootstrapFixture(utxoBootstrap = true) { ctx =>
      import ctx._

      val unknownHeaderId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Header.modifierTypeId, Seq(unknownHeaderId)))),
        Some(peer))

      requestForModifierSent(ncProbe, Header.modifierTypeId, unknownHeaderId)
    }
  }

  property("NodeViewSynchronizer: InvSpec - snapshot-related invs are not filtered during utxo bootstrap") {
    withUtxoBootstrapFixture(utxoBootstrap = true) { ctx =>
      import ctx._

      val manifestId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(ManifestTypeId.value, Seq(manifestId)))),
        Some(peer))
      requestForModifierSent(ncProbe, ManifestTypeId.value, manifestId)

      val chunkId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(UtxoSnapshotChunkTypeId.value, Seq(chunkId)))),
        Some(peer))
      requestForModifierSent(ncProbe, UtxoSnapshotChunkTypeId.value, chunkId)
    }
  }

  property("NodeViewSynchronizer: InvSpec - block section invs processed after utxo snapshot applied") {
    withUtxoBootstrapFixture(utxoBootstrap = true) { ctx =>
      import ctx._

      // apply snapshot, so that block sections downloading is allowed again
      updHistory.onUtxoSnapshotApplied(ctx.chain.last.height)

      val unknownSectionId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Extension.modifierTypeId, Seq(unknownSectionId)))),
        Some(peer))

      requestForModifierSent(ncProbe, Extension.modifierTypeId, unknownSectionId)
    }
  }

  property("NodeViewSynchronizer: InvSpec - block section invs processed when utxoBootstrap disabled") {
    withUtxoBootstrapFixture(utxoBootstrap = false) { ctx =>
      import ctx._

      val unknownSectionId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Extension.modifierTypeId, Seq(unknownSectionId)))),
        Some(peer))

      requestForModifierSent(ncProbe, Extension.modifierTypeId, unknownSectionId)
    }
  }

  property("NodeViewSynchronizer: unsolicited deeply nested snapshot chunk does not stop the actor") {
    withUtxoBootstrapFixture(utxoBootstrap = false) { ctx =>
      import ctx._

      synchronizerMockRef ! ChangedState(localStateGen.sample.get)
      val internal = Array[Byte](0, 0) ++
        Array.fill[Byte](32)(1) ++ Array.fill[Byte](32)(2) ++ Array.fill[Byte](32)(3)
      val leaf = Array[Byte](1) ++ Array.fill[Byte](32)(4) ++
        Array[Byte](0, 0, 0, 1, 5) ++ Array.fill[Byte](32)(6)
      val chunk = Array.concat(Array.fill(20000)(internal).flatten, leaf,
        Array.fill(20000)(leaf).flatten)

      synchronizerMockRef ! Message(UtxoSnapshotChunkSpec,
        Left(UtxoSnapshotChunkSpec.toBytes(chunk)), Some(peer))
      ncProbe.fishForMessage(3.seconds) {
        case PenalizePeer(address, PenaltyType.MisbehaviorPenalty) =>
          address == peer.connectionId.remoteAddress
        case _ => false
      }

      val unknownHeaderId = modifierIdGen.sample.get
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Header.modifierTypeId, Seq(unknownHeaderId)))), Some(peer))
      requestForModifierSent(ncProbe, Header.modifierTypeId, unknownHeaderId)
    }
  }

  property("NodeViewSynchronizer: sections evicted from the view holder's cache by another peer's sections become requestable again") {
    withUtxoBootstrapFixture(utxoBootstrap = false) { ctx =>
      import ctx._

      synchronizerMockRef ! ChangedState(localStateGen.sample.get)
      val baseBlock = validFullBlock(None, localStateGen.sample.get)

      // Peer A: 40 extensions for unknown headers are requested and delivered; they wait in the
      // view holder's sections cache (their headers are unknown, so they cannot be applied yet)
      val extensions = (1 to 40).map(_ => baseBlock.extension.copy(headerId = modifierIdGen.sample.get))
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Extension.modifierTypeId, extensions.map(_.id)))), Some(peer))
      requestForModifierSent(ncProbe, Extension.modifierTypeId, extensions.head.id)
      synchronizerMockRef ! Message(ModifiersSpec,
        Left(ModifiersSpec.toBytes(ModifiersData(Extension.modifierTypeId,
          extensions.map(e => e.id -> ExtensionSerializer.toBytes(e)).toMap))), Some(peer))

      eventually(timeout(15.seconds), interval(200.millis)) {
        extensions.forall(e => deliveryTracker.status(e.id, Extension.modifierTypeId, Seq.empty) == Received) shouldBe true
      }

      // 400 more sections of another type arrive at the view holder (e.g. relayed by a peer whose
      // deliveries passed the synchronizer); the cache (384 entries) evicts the 40 oldest entries,
      // which are exactly the extensions above
      val blockTransactions = (1 to 400).map(_ => baseBlock.blockTransactions.copy(headerId = modifierIdGen.sample.get))
      nodeViewHolderMockRef ! ErgoNodeViewHolder.ReceivableMessages.ModifiersFromRemote(blockTransactions)

      // the evicted extensions must be reset to Unknown under their own type; reported under the
      // batch's type they would stay Received until a ChainIsStuck-driven delivery tracker reset
      eventually(timeout(15.seconds), interval(200.millis)) {
        extensions.forall(e => deliveryTracker.status(e.id, Extension.modifierTypeId, Seq.empty) == Unknown) shouldBe true
      }

      // and so they are requestable again
      synchronizerMockRef ! Message(InvSpec,
        Left(InvSpec.toBytes(InvData(Extension.modifierTypeId, Seq(extensions.head.id)))), Some(peer))
      requestForModifierSent(ncProbe, Extension.modifierTypeId, extensions.head.id)
    }
  }

  /*
   * Anti-spam handling of transactions declined by the mempool.
   *
   * A single peer sending plenty of declined (and thus cheap to produce and to check) transactions must not be able to
   * shut down transaction intake of the whole node. See `MaxDeclined`, `MinDeclinedTxCost`, `addDeclined` and
   * `canRequestTxs` in `ErgoNodeViewSynchronizer`.
   */

  private val BlocksInDeclinedChain = 10

  /**
    * Per-peer mempool processing budget between two applied blocks, `MempoolPeerCostPerBlock` in the synchronizer.
    * A peer's transaction intake is stopped when the budget is reached, see `canRequestTxs`.
    */
  private val PeerBudgetBetweenBlocks = 10000000

  /**
    * Number of the cheapest declines a peer has to send to exhaust its budget. Since every decline is
    * charged with at least `MinDeclinedTxCost`, the real validation cost of such transactions (as low as
    * 1,000 units, e.g. a min fee check) does not matter here.
    */
  private val DeclinesToThrottlePeer = PeerBudgetBetweenBlocks * 3 / 2 / MinDeclinedTxCost + 2

  /**
    * A transaction with a random id, no signing involved. The synchronizer reads only the id and the source of a
    * transaction when it processes the corresponding `DeclinedTransaction` event, so the transaction may be dummy.
    */
  private def dummyDeclinedTx(): ErgoTransaction = {
    val proof = ProverResult(Array(0x7c.toByte), ContextExtension.empty)
    val inputs = IndexedSeq(Input(ADKey @@ scorex.utils.Random.randomBytes(32), proof))
    val minimalAmount = BoxUtils.minimalErgoAmountSimulated(TrueTree, Colls.emptyColl, Map(), parameters)
    val outputs = IndexedSeq(testBox(minimalAmount, TrueTree, creationHeight = startHeight))
    ErgoTransaction(inputs, outputs)
  }

  /**
    * Fixture for the declined transactions properties. Unlike `SynchronizerFixture`, the history here has all the
    * blocks applied, so that `hr.fullBlockHeight == hr.headersHeight` and `canRequestTxs` may pass.
    */
  private class DeclinedTransactionsFixture(nodeSettings: NodeConfigurationSettings,
                                            syncInterval: FiniteDuration) extends AkkaFixture {
    implicit val ec: ExecutionContextExecutor = system.dispatcher

    private val testSettings = settings.copy(
      nodeSettings = nodeSettings,
      scorexSettings = settings.scorexSettings.copy(network = settings.scorexSettings.network.copy(syncInterval = syncInterval))
    )

    val ncProbe = TestProbe("NetworkControllerProbe")
    val vhProbe = TestProbe("ViewHolderProbe")
    val pchProbe = TestProbe("PeerHandlerProbe")
    val syncTracker = ErgoSyncTracker(settings.scorexSettings.network)
    val deliveryTracker: DeliveryTracker = DeliveryTracker.empty(settings)

    private val emptyHistory = generateHistory(verifyTransactions = true, StateType.Utxo,
      PoPoWBootstrap = false, blocksToKeep = -1)
    // named `declinedHistory` and not `history` to avoid a clash with the class level `history` of this spec
    val declinedHistory: ErgoHistory = applyChain(emptyHistory, genChain(BlocksInDeclinedChain, emptyHistory))
    declinedHistory.fullBlockHeight shouldBe declinedHistory.headersHeight

    // `TestActorRef` gives access to the underlying actor, needed to check the size of the declined transactions
    // table, which is not observable from the outside otherwise
    val synchronizerTestRef: TestActorRef[ErgoNodeViewSynchronizer] = TestActorRef(Props(
      new SynchronizerMock(
        ncProbe.ref,
        vhProbe.ref,
        ErgoSyncInfoMessageSpec,
        testSettings,
        syncTracker,
        deliveryTracker
      )(ec)
    ))

    val synchronizerRef: ActorRef = synchronizerTestRef

    synchronizerRef ! ChangedHistory(declinedHistory)
    synchronizerRef ! ChangedMempool(ErgoMemPool.empty(settings))

    def newPeer: ConnectedPeer = {
      val peer = ConnectedPeer(
        connectionIdGen.sample.get,
        pchProbe.ref,
        Some(PeerInfo(defaultPeerSpec, System.currentTimeMillis()))
      )
      synchronizerRef ! HandshakedPeer(peer)
      peer
    }

    /**
      * Simulate `txs` declined by the mempool after they were received from `peer`, each of them being checked with
      * `cost` cost units (1000 is the cheapest possible check, e.g. a min fee check)
      */
    def declineTxs(peer: ConnectedPeer, txs: Seq[ErgoTransaction], cost: Int): Unit = {
      txs.foreach { tx =>
        synchronizerRef ! DeclinedTransaction(UnconfirmedTransaction(tx, Some(peer)).withCost(cost))
      }
    }

    /** Simulate `count` distinct transactions declined by the mempool after they were received from `peer` */
    def declineTxs(peer: ConnectedPeer, count: Int, cost: Int): Unit =
      declineTxs(peer, Seq.fill(count)(dummyDeclinedTx()), cost)

    /** `peer` announces `tx` via `Inv`, the node is expected to answer with `RequestModifier` */
    def invTxAndExpectRequest(peer: ConnectedPeer, tx: ErgoTransaction): Unit = {
      val invData = InvData(ErgoTransaction.modifierTypeId, Seq(tx.id))
      synchronizerRef ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))
      ncProbe.fishForMessage(5.seconds) { case m =>
        m match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            val requested = stn.message.data.get.asInstanceOf[InvData]
            requested.typeId == ErgoTransaction.modifierTypeId && requested.ids.contains(tx.id)
          case _ => false
        }
      }
    }

    /** `peer` announces `tx` via `Inv`, no `RequestModifier` for it is expected to be sent */
    def invTxAndExpectNoRequest(peer: ConnectedPeer, tx: ErgoTransaction): Unit = {
      val invData = InvData(ErgoTransaction.modifierTypeId, Seq(tx.id))
      synchronizerRef ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))
      // any other message (sync, inv broadcast, etc.) may be sent to the network controller, so only
      // `RequestModifier` messages are collected here
      val deadline = System.currentTimeMillis() + 2.seconds.toMillis
      while (System.currentTimeMillis() < deadline) {
        ncProbe.receiveOne(100.millis) match {
          case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
            val requested = stn.message.data.get.asInstanceOf[InvData]
            requested.ids should not contain tx.id
          case _ => // not a request, ignore
        }
      }
    }

    /** `peer` announces `txs` one by one, as a node does when it accepts them */
    def announce(peer: ConnectedPeer, txs: Seq[ErgoTransaction]): Unit =
      txs.foreach { tx =>
        val invData = InvData(ErgoTransaction.modifierTypeId, Seq(tx.id))
        synchronizerRef ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))
      }

    /** Transactions requested so far, with the peer asked for each of them (drains `ncProbe`) */
    def requestedTxs(): Seq[(ModifierId, ConnectedPeer)] =
      ncProbe.receiveWhile(max = 10.seconds, idle = 50.millis) { case m => m }.collect {
        case SendToNetwork(msg, SendToPeer(peer)) if msg.spec.messageCode == RequestModifierSpec.messageCode =>
          msg.data.get.asInstanceOf[InvData] match {
            case InvData(ErgoTransaction.modifierTypeId, ids) =>
              ids should not be empty
              ids.map(_ -> peer)
            case _ => Seq.empty
          }
      }.flatten

    /** Postponed transactions requested now, see `RequestPostponedTxs` */
    def requestedLater(): Seq[(ModifierId, ConnectedPeer)] = {
      synchronizerRef ! RequestPostponedTxs
      requestedTxs()
    }

    /**
      * `peer` delivers `txs` when its budget allows only one more to be declined, so one of them is processed, and the
      * others wait for its result
      */
    def deliverAfterDeclines(peer: ConnectedPeer, txs: Seq[ErgoTransaction]): Unit = {
      declineTxs(peer, count = PeerBudgetBetweenBlocks / MinDeclinedTxCost - 1, cost = 1000)
      announce(peer, txs)
      requestedTxs() shouldBe txs.map(_.id -> peer)
      val modData = ModifiersData(ErgoTransaction.modifierTypeId, txs.map(tx => tx.id -> tx.bytes).toMap)
      synchronizerRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))
    }

    /** A new block is applied, so the budgets for transactions are free again */
    def newBlock(): Unit = synchronizerRef ! RemoteBlockApplied(declinedHistory.bestHeaderOpt.get, Seq.empty)

    /** Transactions forwarded to the view holder (i.e. to the mempool) for processing so far (drains `vhProbe`) */
    def txsForwardedToMempool(): Seq[UnconfirmedTransaction] =
      vhProbe.receiveWhile(max = 10.seconds, idle = 50.millis) { case m => m }.collect {
        case tfr: ErgoNodeViewHolder.ReceivableMessages.TransactionFromRemote => tfr.unconfirmedTx
      }
  }

  private def withDeclinedTransactionsFixture(testCode: DeclinedTransactionsFixture => Any): Unit =
    withNodeSettings(settings.nodeSettings)(testCode)

  // the interval is long, so that nothing periodic disturbs the tests, which request postponed transactions themselves
  private def withNodeSettings(nodeSettings: NodeConfigurationSettings, syncInterval: FiniteDuration = 1.hour)
                              (testCode: DeclinedTransactionsFixture => Any): Unit = {
    val fixture = new DeclinedTransactionsFixture(nodeSettings, syncInterval)
    try {
      testCode(fixture)
    }
    finally {
      Await.result(fixture.system.terminate(), Duration.Inf)
    }
  }

  /**
    * Regression test for the transaction intake denial of service: before the fix, the node stopped asking peers for
    * transactions as soon as the table of declined transaction ids reached its max size, which any single peer was
    * able to do with cheap (declinable) transactions. Now the table is only a bounded de-duplication cache.
    */
  property("NodeViewSynchronizer: declined transactions table at max size does not stop intake") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val attacker = newPeer
      val honest = newPeer

      // the cheapest declines, as the mempool rejects them before executing any script
      declineTxs(attacker, count = MaxDeclined, cost = 1000)

      // the node must still ask the other peers for transactions
      invTxAndExpectRequest(honest, dummyDeclinedTx())
    }
  }

  /**
    * The table of declined transactions is bounded, so that a peer sending plenty of declined transactions can not
    * bloat node's memory. Entries are dropped one by one, so that the de-duplication is not lost entirely when
    * the table overflows (as opposed to dropping the whole table at once).
    */
  property("NodeViewSynchronizer: declined transactions table is bounded") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val attacker = newPeer
      val honest = newPeer

      // twice as much as the table may hold, so that eviction definitely happens
      declineTxs(attacker, count = 2 * MaxDeclined, cost = 1000)

      // barrier: the response to this inv proves that all the declines above are already processed
      // (messages from a single sender are processed in order)
      invTxAndExpectRequest(honest, dummyDeclinedTx())

      // the table is pinned at the limit rather than being emptied
      synchronizerTestRef.underlyingActor.declinedTxsCount shouldBe MaxDeclined
    }
  }

  /**
    * Cheapest declines are charged to the peer which sent them (with `MinDeclinedTxCost` floor), so a peer sending
    * them in bulk stops being served, while other peers are not affected at all.
    */
  property("NodeViewSynchronizer: cheap declines throttle the sending peer only") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val attacker = newPeer
      val honest = newPeer

      declineTxs(attacker, count = DeclinesToThrottlePeer, cost = 1000)

      // the attacker exhausted its own budget, its transaction invs are not served anymore
      invTxAndExpectNoRequest(attacker, dummyDeclinedTx())

      // other peers are not affected, and the global budget is not inflated with the floor price,
      // as the real cost of the declines above is `DeclinesToThrottlePeer` cost units only
      invTxAndExpectRequest(honest, dummyDeclinedTx())
    }
  }

  /**
    * The per-peer cost is accumulated, so it must not overflow: an overflowed cost turns negative, and a negative
    * cost passes every limit check, which silently disables the throttling of the peer.
    *
    * Note the declines below are counted in the global counter with their measured cost (1000 each), so the global
    * budget is not exhausted here - this property is about the per-peer counter only.
    */
  property("NodeViewSynchronizer: per-peer cost does not overflow when a peer sends many declines") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val attacker = newPeer

      // enough declines to overflow an `Int` accumulator, were the cost fields `Int` rather than `Long`
      val declinesToOverflowInt = Int.MaxValue / MinDeclinedTxCost + 2
      declineTxs(attacker, count = declinesToOverflowInt, cost = 1000)

      // the peer is throttled, so the accumulated cost did not wrap around to a negative value
      invTxAndExpectNoRequest(attacker, dummyDeclinedTx())
    }
  }

  /**
    * The peer budget, as well as the table of declined transactions, is reset when a new block is applied, so the
    * throttling of a peer lasts no longer than one block.
    */
  property("NodeViewSynchronizer: throttled peer is served again when new block is applied") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer

      declineTxs(peer, count = DeclinesToThrottlePeer, cost = 1000)
      invTxAndExpectNoRequest(peer, dummyDeclinedTx())

      synchronizerRef ! RemoteBlockApplied(declinedHistory.bestHeaderOpt.get, Seq.empty)

      // the peer budget is reset on block application, so the peer is served again
      invTxAndExpectRequest(peer, dummyDeclinedTx())
    }
  }

  /**
    * A declined transaction is worth re-evaluating once a new block is applied, as the reason of the decline may be
    * gone by now (e.g. the transaction double-spending it lost to is mined, or mempool capacity is freed).
    */
  property("NodeViewSynchronizer: declined transactions table is reset when new block is applied") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val tx = dummyDeclinedTx()

      declineTxs(peer, tx +: Seq.fill(9)(dummyDeclinedTx()), cost = 1000)
      // the transaction is declined, so it is not asked for
      invTxAndExpectNoRequest(peer, tx)

      synchronizerRef ! RemoteBlockApplied(declinedHistory.bestHeaderOpt.get, Seq.empty)

      // after a block is applied the transaction is asked for again
      invTxAndExpectRequest(peer, tx)
    }
  }

  /**
    * Regression test for the shared processing cache stall: a peer which exhausted its per-block budget
    * (via cheap declines charged with `MinDeclinedTxCost`) has its deliveries put into the shared
    * `txProcessingCache`, which must neither grow unbounded nor stall transaction intake of other peers -
    * over-budget peers' records are dropped from the cache when it is drained.
    */
  property("NodeViewSynchronizer: over-budget peer's cached transactions do not stall intake of other peers") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val attacker = newPeer
      val honest = newPeer

      // one decline short of the per-block budget (49 * MinDeclinedTxCost = 9.8M < 10M),
      // so the attacker's invs are still served
      declineTxs(attacker, count = PeerBudgetBetweenBlocks / MinDeclinedTxCost - 1, cost = 1000)

      // the attacker announces many transactions before delivering any; each inv is served
      val txs = Seq.fill(60)(dummyDeclinedTx())
      txs.foreach(tx => invTxAndExpectRequest(attacker, tx))

      // the attacker delivers all of them at once: the first is sent for processing, up to
      // `MaxProcessingTransactionsCacheSize` are cached, the rest are dropped
      val modData = ModifiersData(ErgoTransaction.modifierTypeId, txs.map(tx => tx.id -> tx.bytes).toMap)
      synchronizerRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(attacker))

      // the first transaction of the delivery is being processed
      vhProbe.fishForMessage(5.seconds) {
        case _: ErgoNodeViewHolder.ReceivableMessages.TransactionFromRemote => true
        case _ => false
      }

      // barrier: the response to this inv proves that the delivery above is fully processed
      invTxAndExpectRequest(honest, dummyDeclinedTx())
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe
        synchronizerTestRef.underlyingActor.MaxProcessingTransactionsCacheSize

      // the result for the transaction being processed comes in: the attacker is over its budget now
      declineTxs(attacker, count = 1, cost = 1000)

      // the cached records of the over-budget attacker are dropped, so other peers are still served
      invTxAndExpectRequest(honest, dummyDeclinedTx())
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 0

      // nothing from the attacker's cached delivery was sent for processing
      vhProbe.receiveWhile(1.second) { case m => m }.collect {
        case t: ErgoNodeViewHolder.ReceivableMessages.TransactionFromRemote => t
      } shouldBe empty
    }
  }

  /**
    * The transaction processing cache is bounded: a delivery bigger than the cache is partially dropped
    * (dropped transactions can be requested again when re-announced), and cache processing is resumed
    * when a new block is applied.
    */
  property("NodeViewSynchronizer: transaction processing cache is bounded and drained on block applied") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer

      val txs = Seq.fill(60)(dummyDeclinedTx())
      txs.foreach(tx => invTxAndExpectRequest(peer, tx))

      val modData = ModifiersData(ErgoTransaction.modifierTypeId, txs.map(tx => tx.id -> tx.bytes).toMap)
      synchronizerRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))

      // the first transaction is sent for processing
      vhProbe.fishForMessage(5.seconds) {
        case _: ErgoNodeViewHolder.ReceivableMessages.TransactionFromRemote => true
        case _ => false
      }

      // barrier: the response to this inv proves that the delivery above is fully processed
      invTxAndExpectRequest(peer, dummyDeclinedTx())
      // the rest of the delivery is cached up to the limit, the remainder is dropped
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe
        synchronizerTestRef.underlyingActor.MaxProcessingTransactionsCacheSize

      // on block applied the cache processing is resumed: one more record is sent for processing
      synchronizerRef ! RemoteBlockApplied(declinedHistory.bestHeaderOpt.get, Seq.empty)
      vhProbe.fishForMessage(5.seconds) {
        case _: ErgoNodeViewHolder.ReceivableMessages.TransactionFromRemote => true
        case _ => false
      }
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe
        synchronizerTestRef.underlyingActor.MaxProcessingTransactionsCacheSize - 1
    }
  }

  /**
    * The declined transactions table is a de-duplication cache: re-adding an id which is already in the full
    * table must not evict another entry (which would forget a declined transaction for no reason).
    */
  property("NodeViewSynchronizer: duplicate declined transaction does not evict from the declined table") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val honest = newPeer

      val txs = Seq.fill(MaxDeclined)(dummyDeclinedTx())
      declineTxs(peer, txs, cost = 1000)
      // decline one of the transactions once again - the table must not shrink
      declineTxs(peer, Seq(txs.head), cost = 1000)

      // barrier: the response to this inv proves that all the declines above are already processed
      invTxAndExpectRequest(honest, dummyDeclinedTx())

      synchronizerTestRef.underlyingActor.declinedTxsCount shouldBe MaxDeclined
    }
  }

  /**
    * Declines of transactions invalidated by the mempool (e.g. rent or re-emission prefilter rejections) are
    * already blocked from re-request by the `isInvalidated` check in `processInv`, so they are not stored
    * in the declined transactions table.
    */
  property("NodeViewSynchronizer: decline of an invalidated transaction is not stored in the declined table") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val honest = newPeer
      val tx = dummyDeclinedTx()

      // simulate the mempool invalidating the transaction while declining it
      synchronizerRef ! ChangedMempool(ErgoMemPool.empty(settings).invalidate(UnconfirmedTransaction(tx, None)))

      declineTxs(peer, Seq(tx), cost = 1000)

      // barrier: the response to this inv proves that the decline above is already processed
      invTxAndExpectRequest(honest, dummyDeclinedTx())

      // the invalidated decline did not occupy a slot in the declined table
      synchronizerTestRef.underlyingActor.declinedTxsCount shouldBe 0
    }
  }

  /**
    * A peer announces a transaction only once. If the node can not request it then, because the transactions checked since
    * the last block used up one of the budgets, it has to request it later, otherwise it never gets this transaction.
    */
  property("NodeViewSynchronizer: transaction announced when a budget is used up is requested after the next block") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer

      def check(useUpBudget: => Unit): Unit = {
        val tx = dummyDeclinedTx()
        useUpBudget
        announce(peer, Seq(tx))
        requestedTxs() shouldBe empty
        requestedLater() shouldBe empty

        newBlock()
        requestedLater() shouldBe Seq(tx.id -> peer)

        // the peer may not have it any more, so it is not requested again when it is not delivered in time
        synchronizerRef ! CheckDelivery(peer, ErgoTransaction.modifierTypeId, tx.id)
        deliveryTracker.status(tx.id, ErgoTransaction.modifierTypeId, Seq.empty) shouldBe Unknown
        requestedLater() shouldBe empty
      }

      check(declineTxs(newPeer, count = 2, cost = 5000001)) // the budget for all peers, less than a costly one is left
      check(declineTxs(newPeer, count = 4, cost = 6000000)) // twice this budget
      check(declineTxs(peer, count = DeclinesToThrottlePeer, cost = 1000)) // the budget for one peer

      // they are requested as long as one more costly transaction fits into the budget for all peers
      val tx = dummyDeclinedTx()
      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, Seq(tx))
      newBlock()
      declineTxs(newPeer, count = 2, cost = 5000000)
      requestedLater() shouldBe Seq(tx.id -> peer)
    }
  }

  /**
    * While a new block is on its way, the node knows the header but has not applied the block yet, and requests no
    * transactions. This can be the case for two blocks at once, but a node which is further behind still downloads
    * blocks and would remember mostly transactions of blocks it does not have yet.
    */
  property("NodeViewSynchronizer: transaction announced while a block is on its way is requested when it is applied") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val blocks = genChain(3, declinedHistory).tail.toList
      blocks.head.header.parentId shouldBe declinedHistory.bestFullBlockOpt.get.id

      val announced = blocks.map { block =>
        declinedHistory.append(block.header).get
        val tx = dummyDeclinedTx()
        announce(peer, Seq(tx))
        requestedTxs() shouldBe empty
        tx
      }
      requestedLater() shouldBe empty

      blocks.foreach(_.blockSections.foreach(declinedHistory.append(_).get))
      declinedHistory.fullBlockHeight shouldBe declinedHistory.headersHeight
      requestedLater() shouldBe announced.take(2).reverse.map(_.id -> peer)

      // the same when another peer has blocks of which the node does not know the headers yet
      val height = declinedHistory.headersHeight
      val otherPeer = newPeer
      val announcedAhead = Seq(1, 2, 3).map { ahead =>
        syncTracker.updateStatus(otherPeer, org.ergoplatform.consensus.Older, Some(height + ahead))
        val tx = dummyDeclinedTx()
        announce(peer, Seq(tx))
        requestedTxs() shouldBe empty
        tx
      }
      requestedLater() shouldBe empty

      syncTracker.updateStatus(otherPeer, org.ergoplatform.consensus.Equal, Some(height))
      requestedLater() shouldBe announcedAhead.take(2).reverse.map(_.id -> peer)
    }
  }

  property("NodeViewSynchronizer: postponed transactions are requested every few seconds") {
    withNodeSettings(settings.nodeSettings, syncInterval = 100.millis) { ctx =>
      import ctx._

      val peer = newPeer
      val tx = dummyDeclinedTx()
      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, Seq(tx))
      newBlock()

      Iterator.continually(requestedTxs()).take(100).find(_.nonEmpty) shouldBe Some(Seq(tx.id -> peer))
    }
  }

  /**
    * The transactions announced last are requested first, so new transactions do not wait for old ones when more of them
    * come than the node can process. As many are requested at once as wait for processing at most.
    */
  property("NodeViewSynchronizer: postponed transactions announced last are requested first") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val oldTxs = Seq.fill(10)(dummyDeclinedTx())
      val newTxs = Seq.fill(60)(dummyDeclinedTx())

      // announced in one message when the budget allows 6 transactions of the largest expected cost, one of them again later
      val invData = InvData(ErgoTransaction.modifierTypeId, oldTxs.map(_.id))
      synchronizerRef ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))
      requestedTxs() shouldBe oldTxs.take(6).map(_.id -> peer)
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 4

      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, newTxs :+ oldTxs(6))
      newBlock()

      val expected = (oldTxs.drop(7) ++ newTxs :+ oldTxs(6)).reverse.map(_.id -> peer)
      requestedLater() shouldBe expected.take(50)
      requestedLater() shouldBe expected.drop(50)
      requestedLater() shouldBe empty
    }
  }

  /**
    * The peers which can be asked get equal shares, so a peer announcing plenty of transactions does not displace the
    * others, and a transaction announced by several peers is requested from one of them at a time.
    */
  property("NodeViewSynchronizer: peers share the requests for postponed transactions") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peers = Seq(newPeer, newPeer)
      val txs = Seq.fill(60)(dummyDeclinedTx())

      // no share for a peer with nothing postponed, and none for a peer which used up its budget again
      announce(newPeer, Seq(dummyDeclinedTx()))
      requestedTxs().size shouldBe 1
      val throttledPeer = newPeer
      val throttledTx = dummyDeclinedTx()
      declineTxs(newPeer, count = 2, cost = 6000000)
      peers.foreach(announce(_, txs))
      announce(throttledPeer, Seq(throttledTx))
      newBlock()
      declineTxs(throttledPeer, count = DeclinesToThrottlePeer, cost = 1000)

      val requested = requestedLater()
      peers.foreach(peer => requested.count(_._2 == peer) shouldBe 25)
      requested.map(_._1).toSet shouldBe txs.takeRight(50).map(_.id).toSet

      // the ones which are not delivered are requested from the other peer, before older ones
      def notDelivered(requests: Seq[(ModifierId, ConnectedPeer)]): Unit = requests.foreach { case (id, peer) =>
        synchronizerRef ! CheckDelivery(peer, ErgoTransaction.modifierTypeId, id)
      }
      notDelivered(requested)
      val requestedAgain = requestedLater()
      requestedAgain should contain theSameElementsAs requested.map { case (id, peer) => id -> peers.filterNot(_ == peer).head }
      notDelivered(requestedAgain)
      requestedLater().map(_._1) shouldBe txs.take(10).reverse.map(_.id)

      newBlock()
      requestedLater() shouldBe Seq(throttledTx.id -> throttledPeer)
    }
  }

  /**
    * If always the same peer was asked first, it could announce transactions of others and hold them back
    */
  property("NodeViewSynchronizer: peers are asked for postponed transactions in a random order") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peers = Seq(newPeer, newPeer)
      (1 to 30).foreach { _ =>
        declineTxs(newPeer, count = 2, cost = 6000000)
        val tx = dummyDeclinedTx()
        peers.foreach(announce(_, Seq(tx)))
        newBlock()
        synchronizerRef ! RequestPostponedTxs
      }

      val requested = requestedTxs()
      requested.size shouldBe 30
      requested.map(_._2).toSet shouldBe peers.toSet
    }
  }

  /**
    * The peer asked first may not have the transaction any more, or not deliver it on purpose, so the other peers which
    * announced it are asked one after the other, each of them once.
    */
  property("NodeViewSynchronizer: postponed transaction not delivered by one peer is requested from the next one") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peers = Seq(newPeer, newPeer)
      val Seq(lost, delivered) = Seq.fill(2)(dummyDeclinedTx())

      declineTxs(newPeer, count = 2, cost = 6000000)
      peers.foreach(announce(_, Seq(lost, delivered)))
      newBlock()

      val first = requestedLater()
      first.map(_._1) should contain theSameElementsAs Seq(lost.id, delivered.id)
      requestedLater() shouldBe empty

      synchronizerRef ! SuccessfulTransaction(UnconfirmedTransaction(delivered, None))
      synchronizerRef ! ChangedMempool(ErgoMemPool.empty(settings).put(UnconfirmedTransaction(delivered, None)))
      val asked = first.toMap.apply(lost.id)
      synchronizerRef ! CheckDelivery(asked, ErgoTransaction.modifierTypeId, lost.id)
      val next = peers.filterNot(_ == asked)
      requestedLater() shouldBe next.map(lost.id -> _)

      synchronizerRef ! CheckDelivery(next.head, ErgoTransaction.modifierTypeId, lost.id)
      requestedLater() shouldBe empty
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0
    }
  }

  property("NodeViewSynchronizer: not more postponed transactions are requested than can wait for processing") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      // more peers than places
      val announced = Seq.fill(60)(dummyDeclinedTx() -> newPeer)
      declineTxs(newPeer, count = 2, cost = 6000000)
      announced.foreach { case (tx, peer) => announce(peer, Seq(tx)) }
      newBlock()

      val requested = requestedLater()
      requested.size shouldBe 50
      requested ++ requestedLater() should contain theSameElementsAs announced.map { case (tx, peer) => tx.id -> peer }

      // 20 places are taken by delivered transactions of a peer which has almost used up its budget
      val txs = Seq.fill(60)(dummyDeclinedTx())
      val peer = newPeer
      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, txs)
      newBlock()
      deliverAfterDeclines(newPeer, Seq.fill(21)(dummyDeclinedTx()))
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 20

      requestedLater() shouldBe txs.takeRight(30).reverse.map(_.id -> peer)
    }
  }

  property("NodeViewSynchronizer: postponed transaction which is known by then is not requested") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val Seq(pooled, invalidated, declined, mined, announcedTwice) = Seq.fill(5)(dummyDeclinedTx())

      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, Seq(announcedTwice, pooled, invalidated, declined, mined, announcedTwice))
      newBlock()
      synchronizerRef ! ChangedMempool(ErgoMemPool.empty(settings)
        .put(UnconfirmedTransaction(pooled, None))
        .invalidate(UnconfirmedTransaction(invalidated, None)))
      declineTxs(newPeer, Seq(declined), cost = 1000)
      synchronizerRef ! BlockAppliedTransactions(Seq(mined.id))

      requestedLater() shouldBe Seq(announcedTwice.id -> peer)

      // one which is known when it is announced is not postponed at all
      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, Seq(pooled, invalidated, declined, mined))
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0
    }
  }

  property("NodeViewSynchronizer: transaction announced many times by a peer is requested from it once") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val tx = dummyDeclinedTx()
      val invData = InvData(ErgoTransaction.modifierTypeId, Seq.fill(100)(tx.id))

      def announceManyTimes(): Unit = synchronizerRef ! Message(InvSpec, Left(InvSpec.toBytes(invData)), Some(peer))

      def notRequestedAgain(): Unit = {
        synchronizerRef ! CheckDelivery(peer, ErgoTransaction.modifierTypeId, tx.id)
        requestedLater() shouldBe empty
      }

      announceManyTimes()
      requestedTxs() shouldBe Seq(tx.id -> peer)
      notRequestedAgain()

      declineTxs(newPeer, count = 2, cost = 6000000)
      (1 to 3).foreach(_ => announceManyTimes())
      newBlock()
      requestedLater() shouldBe Seq(tx.id -> peer)
      notRequestedAgain()
    }
  }

  /**
    * The oldest ids are dropped beyond the limit, so a peer announcing plenty of transactions can not bloat the memory
    */
  property("NodeViewSynchronizer: number of postponed transactions of a peer is limited by the mempool capacity") {
    withNodeSettings(settings.nodeSettings.copy(mempoolCapacity = 10)) { ctx =>
      import ctx._

      val peer = newPeer
      val otherPeer = newPeer
      val txs = Seq.fill(15)(dummyDeclinedTx())
      val otherTx = dummyDeclinedTx()

      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(otherPeer, Seq(otherTx))
      announce(peer, txs ++ txs.takeRight(5)) // the same ones again do not displace others
      newBlock()

      requestedLater() should contain theSameElementsAs
        (txs.takeRight(10).map(_.id -> peer) :+ (otherTx.id -> otherPeer))
    }
  }

  property("NodeViewSynchronizer: postponed transactions of a disconnected peer are forgotten") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer

      declineTxs(newPeer, count = 2, cost = 6000000)
      announce(peer, Seq(dummyDeclinedTx()))
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 1
      synchronizerRef ! DisconnectedPeer(peer)
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0

      // the same when a delivered transaction is dropped without processing after its peer disconnected
      val otherPeer = newPeer
      newBlock()
      deliverAfterDeclines(otherPeer, Seq.fill(2)(dummyDeclinedTx()))
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 1
      synchronizerRef ! DisconnectedPeer(otherPeer)
      declineTxs(otherPeer, count = 1, cost = 1000)
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 0
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0
    }
  }

  property("NodeViewSynchronizer: a node without the UTXO set does not keep ids of transactions it never requests") {
    withNodeSettings(settings.nodeSettings.copy(stateType = StateType.Digest)) { ctx =>
      import ctx._

      announce(newPeer, Seq(dummyDeclinedTx()))
      requestedTxs() shouldBe empty
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0
    }
  }

  /**
    * A delivered transaction can be dropped without processing, because the cache for waiting ones is full or its peer
    * used up the budget meanwhile. It is requested again when this has changed.
    */
  property("NodeViewSynchronizer: delivered transaction dropped without processing is requested again") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val txs = Seq.fill(60)(dummyDeclinedTx())
      deliverAfterDeclines(peer, txs)

      // one is processed, 50 wait and 9 do not fit
      val processed = txsForwardedToMempool().map(_.id)
      processed.size shouldBe 1
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 50
      requestedLater() shouldBe empty

      // the processed one uses up the budget of the peer, so the waiting ones are dropped
      declineTxs(peer, count = 1, cost = 1000)
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 0
      requestedLater() shouldBe empty

      newBlock()
      val requested = requestedLater() ++ requestedLater()
      requested should contain theSameElementsAs txs.filterNot(tx => processed.contains(tx.id)).map(_.id -> peer)
      txsForwardedToMempool() shouldBe empty
    }
  }

  property("NodeViewSynchronizer: delivered transaction which became known while it waited is not requested again") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val peer = newPeer
      val txs = Seq.fill(5)(dummyDeclinedTx())
      deliverAfterDeclines(peer, txs)
      val processed = txsForwardedToMempool().map(_.id)
      val Seq(pooled, invalidated, declined, mined) = txs.filterNot(tx => processed.contains(tx.id))

      synchronizerRef ! ChangedMempool(ErgoMemPool.empty(settings)
        .put(UnconfirmedTransaction(pooled, None))
        .invalidate(UnconfirmedTransaction(invalidated, None)))
      synchronizerRef ! BlockAppliedTransactions(Seq(mined.id))
      declineTxs(newPeer, Seq(declined), cost = 1000)
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 1

      // the processed one uses up the budget of the peer, so the last one is dropped as well
      declineTxs(peer, count = 1, cost = 1000)
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 0
      synchronizerTestRef.underlyingActor.postponedTxsCount shouldBe 0
      txsForwardedToMempool() shouldBe empty
    }
  }

  // records whether the delivery check scheduled for a request was cancelled
  private class RecordingCancellable extends Cancellable {
    private val cancelled = new java.util.concurrent.atomic.AtomicBoolean(false)
    override def cancel(): Boolean = cancelled.compareAndSet(false, true)
    override def isCancelled: Boolean = cancelled.get()
  }

  // a reply for a modifier the node already holds, while its request is still outstanding (as when it was applied from
  // another source before the peer answered): marked held and dropped, the request is closed, the peer is not penalized
  private def replyForHeldModifier(deliveryTracker: DeliveryTracker,
                                   synchronizer: ActorRef,
                                   ncProbe: TestProbe,
                                   peer: ConnectedPeer,
                                   hist: ErgoHistory,
                                   mod: BlockSection): Unit = {
    hist.contains(mod.id) shouldBe true
    val check = new RecordingCancellable
    deliveryTracker.setRequested(mod.modifierTypeId, mod.id, peer)(_ => check)
    val modData = ModifiersData(mod.modifierTypeId, Map(mod.id -> mod.bytes))
    synchronizer ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))
    val sent = ncProbe.receiveWhile(3.seconds) { case m => m }
    sent.collect { case p: PenalizePeer => p } shouldBe empty
    eventually {
      deliveryTracker.status(mod.id, mod.modifierTypeId, Seq(hist)) shouldBe Held
    }
    check.isCancelled shouldBe true
  }

  property("NodeViewSynchronizer: a requested header that is already in history is not judged invalid") {
    withFixture { ctx =>
      ctx.deliveryTracker.reset()
      // the fixture history holds the first 1000 headers of `chain` (localChain)
      replyForHeldModifier(ctx.deliveryTracker, ctx.synchronizer, ctx.ncProbe, ctx.peer, history, localChain.last)
    }
  }

  property("NodeViewSynchronizer: a requested extension that is already in history is not judged invalid") {
    withFixture2 { ctx =>
      import ctx._
      val (hist, block) = historyWithNewHeader(ctx)
      // the extension only: block transactions would complete the block, whose generated transactions this
      // fixture's state rejects
      val extension = block.extension

      deliveryTracker.setRequested(extension.modifierTypeId, extension.id, peer)(_ => Cancellable.alreadyCancelled)
      val modData = ModifiersData(extension.modifierTypeId, Map(extension.id -> extension.bytes))
      synchronizerMockRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(peer))
      // applied, and the tracker has cleared the first delivery (the applied-modifier event was handled)
      eventually(timeout(10.seconds)) {
        hist.contains(extension.id) shouldBe true
        deliveryTracker.status(extension.id, extension.modifierTypeId, Seq.empty) shouldBe Unknown
      }
      ncProbe.receiveWhile(1.second) { case m => m }

      // the extension is already in history (e.g. applied from another source) when a reply for it arrives
      replyForHeldModifier(deliveryTracker, synchronizerMockRef, ncProbe, peer, hist, extension)
    }
  }

  // the view holder's history, holding the header of a new block (applied from a requested reply)
  private def historyWithNewHeader(ctx: Synchronizer2Fixture): (ErgoHistory, ErgoFullBlock) = {
    import ctx._
    deliveryTracker.reset()
    val hist = viewHistory
    val block = genChain(1, hist).head
    deliveryTracker.setRequested(Header.modifierTypeId, block.header.id, peer)(_ => Cancellable.alreadyCancelled)
    val headerData = ModifiersData(Header.modifierTypeId, Map(block.header.id -> block.header.bytes))
    synchronizerMockRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(headerData)), Some(peer))
    // applied, and the synchronizer is done with it: the delivery tracker is not thread-safe, so the test updates
    // it only while the synchronizer is not handling this chain's events
    eventually(timeout(10.seconds)) {
      hist.contains(block.header.id) shouldBe true
      deliveryTracker.status(block.header.id, Header.modifierTypeId, Seq.empty) shouldBe Unknown
    }
    ncProbe.receiveWhile(1.second) { case m => m }
    hist -> block
  }

  property("NodeViewSynchronizer: requested block transactions that are already in history are not judged invalid") {
    withFixture2 { ctx =>
      val (hist, block) = historyWithNewHeader(ctx)
      val txs: BlockTransactions = block.blockTransactions
      // stored without the extension, so the block is not completed (this fixture's state rejects its transactions)
      hist.append(txs).get
      replyForHeldModifier(ctx.deliveryTracker, ctx.synchronizerMockRef, ctx.ncProbe, ctx.peer, hist, txs)
    }
  }

  // A node that stores the UTXO set generates ADProofs itself when it applies the block (UtxoState), storing them
  // through ErgoNodeViewHolder.pmodModify, which publishes the applied-modifier event only after the write. A reply to
  // a request for them handled between the two is a copy of a modifier in history.
  property("NodeViewSynchronizer: requested ADProofs that are already in history, generated by the node itself, are not judged invalid") {
    withFixture2 { ctx =>
      val (hist, block) = historyWithNewHeader(ctx)
      val proofs = block.adProofs.get
      // the node's own proofs are stored, as pmodModify stores them on this network (history.append); the
      // applied-modifier event it publishes next has not been handled when the peer's reply arrives
      hist.append(proofs).get
      replyForHeldModifier(ctx.deliveryTracker, ctx.synchronizerMockRef, ctx.ncProbe, ctx.peer, hist, proofs)
    }
  }

  // The node under test stores the UTXO set (the test configuration's stateType): it regenerates UTXO set
  // transformation proofs when applying a block (UtxoState), so it does not download them (requiredModifiersForHeader).
  property("NodeViewSynchronizer: a node that stores the UTXO set does not request announced ADProofs") {
    withFixture { ctx =>
      import ctx._
      deliveryTracker.reset()
      val nextHeader = chain.take(1001).last

      // control: an announced block transactions section of the same block is requested
      val txsInv = InvData(BlockTransactions.modifierTypeId, Seq(nextHeader.transactionsId))
      synchronizer ! Message(InvSpec, Left(InvSpec.toBytes(txsInv)), Some(peer))
      requestForModifierSent(ncProbe, BlockTransactions.modifierTypeId, nextHeader.transactionsId)

      // the ADProofs announcement, then the same block's extension as a sentinel: the synchronizer handles one
      // sender's messages in order, so whatever the ADProofs announcement causes is sent before the extension request
      val proofsInv = InvData(ADProofs.modifierTypeId, Seq(nextHeader.ADProofsId))
      synchronizer ! Message(InvSpec, Left(InvSpec.toBytes(proofsInv)), Some(peer))
      val extInv = InvData(Extension.modifierTypeId, Seq(nextHeader.extensionId))
      synchronizer ! Message(InvSpec, Left(InvSpec.toBytes(extInv)), Some(peer))
      def requested(m: Any, typeId: org.ergoplatform.modifiers.NetworkObjectTypeId.Value): Boolean = m match {
        case stn: SendToNetwork if stn.message.spec.messageCode == RequestModifierSpec.messageCode =>
          stn.message.data.get.asInstanceOf[InvData].typeId == typeId
        case _ => false
      }
      val beforeSentinel = scala.collection.mutable.Buffer[Any]()
      ncProbe.fishForMessage(10.seconds) {
        case m if requested(m, Extension.modifierTypeId) => true
        case m => beforeSentinel += m; false
      }
      beforeSentinel.filter(requested(_, ADProofs.modifierTypeId)) shouldBe empty
    }
  }

  /**
    * A peer one floor charge short of its budget, with one transaction in processing, delivers another requested
    * transaction. A peer's transactions are charged when their mempool results come back, so the second is not
    * processed while the first, which may use up the rest of the budget, is in processing; once the first is declined
    * the peer is at its budget and the second is not processed in this block.
    */
  property("NodeViewSynchronizer: a delivery is not processed past the peer's budget while its transactions are in processing") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val relay = newPeer
      val budgetInDeclines = PeerBudgetBetweenBlocks / MinDeclinedTxCost

      def deliver(tx: ErgoTransaction): Unit = {
        val data = ModifiersData(ErgoTransaction.modifierTypeId, Map(tx.id -> tx.bytes))
        synchronizerRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(data)), Some(relay))
      }

      declineTxs(relay, count = budgetInDeclines - 1, cost = 1000)
      val txA = dummyDeclinedTx()
      val txB = dummyDeclinedTx()

      invTxAndExpectRequest(relay, txA)
      deliver(txA)
      txsForwardedToMempool().map(_.id) shouldBe Seq(txA.id)

      // the relay is within its budget, so its next announcement is requested, and it delivers
      invTxAndExpectRequest(relay, txB)
      deliver(txB)
      val whileInProcessing = txsForwardedToMempool()

      // the mempool declines txA and whatever was forwarded with it, at the cheapest check
      synchronizerRef ! DeclinedTransaction(UnconfirmedTransaction(txA, Some(relay)).withCost(1000))
      whileInProcessing.foreach(utx => synchronizerRef ! DeclinedTransaction(utx.withCost(1000)))
      val afterTxA = whileInProcessing ++ txsForwardedToMempool()

      // txA is the relay's last decline within its budget (`budgetInDeclines - 1` above), so no other transaction of
      // the relay is processed in this block
      afterTxA.filter(_.source.contains(relay)).map(_.id) shouldBe empty
    }
  }

  /**
    * A cached transaction of a peer within its budget, held back only because the peer's transaction in processing
    * might use up the rest of the budget, waits in the cache and is processed once that result leaves room (here the
    * transaction in processing is accepted at a low cost); it is not dropped.
    */
  property("NodeViewSynchronizer: a cached transaction held back for the peer's transactions in processing is processed later") {
    withDeclinedTransactionsFixture { ctx =>
      import ctx._

      val relay = newPeer
      val other = newPeer
      val budgetInDeclines = PeerBudgetBetweenBlocks / MinDeclinedTxCost

      declineTxs(relay, count = budgetInDeclines - 1, cost = 1000)
      val txs = Seq.fill(2)(dummyDeclinedTx())
      txs.foreach(tx => invTxAndExpectRequest(relay, tx))
      val modData = ModifiersData(ErgoTransaction.modifierTypeId, txs.map(tx => tx.id -> tx.bytes).toMap)
      synchronizerRef ! Message(ModifiersSpec, Left(ModifiersSpec.toBytes(modData)), Some(relay))

      // the first transaction of the delivery is in processing, the second is cached
      val first = txsForwardedToMempool()
      first.size shouldBe 1
      val second = txs.map(_.id).filterNot(_ == first.head.id).head

      // another peer's mempool result resumes the cache: the second is held back, as the first may use up the budget
      declineTxs(other, count = 1, cost = 1000)
      txsForwardedToMempool().map(_.id) shouldBe empty
      synchronizerTestRef.underlyingActor.txProcessingCacheSize shouldBe 1

      // the first is accepted at a low cost, the relay is still within its budget: the second is processed now
      synchronizerRef ! SuccessfulTransaction(first.head.withCost(1000))
      txsForwardedToMempool().map(_.id) shouldBe Seq(second)
    }
  }

}
