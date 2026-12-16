package org.ergoplatform.nodeView.history

import org.ergoplatform.consensus.ProgressInfo
import org.ergoplatform.mining.difficulty.DifficultySerializer
import org.ergoplatform.modifiers.history.extension.{Extension, ExtensionCandidate}
import org.ergoplatform.modifiers.history.HeaderChain
import org.ergoplatform.modifiers.history.header.{Header, PreGenesisHeader}
import org.ergoplatform.nodeView.history.ErgoHistoryUtils._
import org.ergoplatform.nodeView.history.storage.modifierprocessors.FullBlockProcessor
import org.ergoplatform.modifiers.{BlockSection, ErgoFullBlock}
import org.ergoplatform.nodeView.ErgoModifiersCache
import org.ergoplatform.nodeView.state.StateType
import org.ergoplatform.settings.Constants.HashLength
import org.ergoplatform.utils.{ErgoCorePropertyTest, NoShrink}
import org.ergoplatform.utils.ErgoCoreTestConstants.{defaultExtension, defaultMinerSecretNumber, powScheme}
import org.ergoplatform.consensus.ModifierSemanticValidity._
import scorex.crypto.hash.Digest32
import scorex.db.ByteArrayWrapper
import scorex.util.idToBytes

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class VerifyADHistorySpecification extends ErgoCorePropertyTest with NoShrink {
  import org.ergoplatform.utils.HistoryTestHelpers._
  import org.ergoplatform.utils.generators.ChainGenerator._
  import org.ergoplatform.utils.generators.CoreObjectGenerators.{smallInt, positiveLongGen}
  import org.ergoplatform.utils.generators.ErgoCoreGenerators.smallPositiveInt
  import org.ergoplatform.tools.MinerBench._

  type PM = BlockSection

  private def genHistory(blocksNum: Int = 0,
                         minFullHeight: Option[Int] = Some(GenesisHeight),
                         votingLength: Option[Int] = None): (ErgoHistory, Seq[ErgoFullBlock]) = {
    val inHistory = generateHistory(
      verifyTransactions = true,
      StateType.Digest,
      PoPoWBootstrap = false,
      BlocksToKeep,
      votingLength = votingLength
    )
    minFullHeight.foreach { h =>
      inHistory.writeMinimalFullBlockHeight(h)
      inHistory.isHeadersChainSyncedVar = true
    }

    if (blocksNum > 0) {
      val chain = genChain(blocksNum, inHistory)
      (applyChain(inHistory, chain), chain)
    } else {
      (inHistory, Seq.empty)
    }
  }

  property("Forks that include genesis block") {
    var (history, _) = genHistory()
    val fork1 = genChain(3, history)
    val fork2 = genChain(2, history)
    val fork3 = genChain(4, history)

    // apply 3 headers long chain
    history = applyChain(history, fork1)
    history.bestFullBlockOpt.get.header shouldBe history.bestHeaderOpt.get
    history.bestHeaderOpt.get shouldBe fork1.last.header

    // apply 2 headers long chain, should stay on previous one
    history = applyChain(history, fork2)
    history.bestFullBlockOpt.get.header shouldBe history.bestHeaderOpt.get
    history.bestHeaderOpt.get shouldBe fork1.last.header

    // apply 4 headers long chain, should update chain
    history = applyChain(history, fork3)
    history.bestHeaderOpt.get shouldBe fork3.last.header
    history.bestFullBlockOpt.get.header.height shouldBe fork3.last.header.height

  }


  property("ErgoModifiersCache.findCandidateKey() should find headers in case of forks") {
    val modifiersCache = new ErgoModifiersCache(Int.MaxValue)

    var (history, _) = genHistory(2)

    val fork1 = genChain(2, history).tail
    val fork2 = genChain(3, history).tail

    history = applyChain(history, fork1)

    fork2.foreach { fb =>
      modifiersCache.put(fb.header.id, fb.header)
    }
    history.applicable(fork2.head.header) shouldBe true
    modifiersCache.contains(fork2.head.header.id) shouldBe true
    modifiersCache.findCandidateKey(history).isDefined shouldBe true
  }

  property("should not be able to apply blocks older than blocksToKeep") {
    var history = genHistory()._1
    history.bestFullBlockOpt shouldBe None

    val chain = genChain(BlocksToKeep * 2)

    history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    history.bestHeaderOpt.get shouldBe chain.last.header
    history.bestFullBlockOpt shouldBe None

    val fullBlocksToApply = chain.tail
    history.updateBestFullBlock(fullBlocksToApply(BlocksToKeep - 1).header)

    history.applicable(chain.head.blockTransactions) shouldBe false

    history = applyBlock(history, fullBlocksToApply.head)
    history.bestFullBlockOpt.get.header shouldBe fullBlocksToApply.head.header

    history.applicable(chain.head.blockTransactions) shouldBe false

    fullBlocksToApply.tail.foreach { f =>
      history = applyBlock(history, f)
    }
    history.bestFullBlockOpt.get.header shouldBe fullBlocksToApply.last.header

    //block sections should be already pruned
    fullBlocksToApply.head.header.sectionIds.foreach(id => history.contains(id._2) shouldBe false)

    //block transactions should not be able to apply since they are too far back in history
    fullBlocksToApply.head.blockSections.foreach(s => history.applicable(s) shouldBe false)
  }

  property("proofs and transactions application in random order with forks") {
    forAll(smallInt, positiveLongGen) { (chainHeight, seed) =>
      whenever(chainHeight > 0) {
        val (history, chain) = genHistory(1)
        val r = new Random(seed)
        val genesis = chain.head
        history.bestFullBlockOpt shouldBe Some(genesis)

        val chains = Seq(genChain(chainHeight, genesis), genChain(chainHeight + 1, genesis)).map(_.tail)
        chains.foreach(chain => applyHeaderChain(history, HeaderChain(chain.map(_.header))))
        val indices: Seq[(Int, Int)] = chains.indices.flatMap { chainIndex =>
          val chain = chains(chainIndex)
          chain.indices.map(blockIndex => (chainIndex, blockIndex))
        }

        val appended: ArrayBuffer[ErgoFullBlock] = ArrayBuffer.empty

        def findBestBlock(appendedToCheck: Seq[ErgoFullBlock]): ErgoFullBlock = {
          def firstInAppended(h: Header): Header = {
            appended.find(_.header.id == h.parentId).map(_.header) match {
              case Some(prev) => firstInAppended(prev)
              case None => h
            }
          }

          if (appendedToCheck.isEmpty) {
            genesis
          } else {
            val best = appendedToCheck.maxBy(_.header.height)
            if (firstInAppended(best.header).parentId == genesis.id) {
              best
            } else {
              findBestBlock(appendedToCheck.filterNot(_.id == best.id))
            }
          }
        }

        r.shuffle(indices).foreach { i =>
          val block = chains(i._1)(i._2)
          val sectionsToAppend = block.blockSections.filterNot(_.modifierTypeId == Extension.modifierTypeId)
          r.shuffle(sectionsToAppend).foreach(s => history.append(s) shouldBe 'success)

          appended += block

          sectionsToAppend.forall(history.contains) shouldBe true
        }
      }
    }
  }

  property("apply proofs that link incomplete chain") {
    var history = genHistory()._1
    val chain = genChain(4)

    val block0 = chain.head
    val block1 = chain(1)
    val block2 = chain(2)
    val block3 = chain(3)

    applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    history.bestFullBlockOpt shouldBe None
    history.bestHeaderOpt shouldBe Some(block3.header)

    history = applySection(history, block0.adProofs.get)
    history.contains(block0.adProofs.get.id) shouldBe true

    history = applySection(history, block2.adProofs.get)
    history.contains(block2.adProofs.get.id) shouldBe true

    history = applySection(history, block3.adProofs.get)
    history.contains(block3.adProofs.get.id) shouldBe true

    history = applySection(history, block1.adProofs.get)
    history.contains(block1.adProofs.get.id) shouldBe true

    history = applyBlock(history, block0)
    history = applyBlock(history, block1)
    history = applyBlock(history, block2)
    history = applyBlock(history, block3)

    history.bestFullBlockOpt shouldBe Some(block3)
  }

  property("bootstrap from headers and last full blocks") {
    var history = genHistory()._1
    history.bestFullBlockOpt shouldBe None

    val chain = genChain(BlocksToKeep * 2)

    history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    history.bestHeaderOpt.value shouldBe chain.last.header
    history.bestFullBlockOpt shouldBe None
    history.updateBestFullBlock(chain.last.header)

    val fullBlocksToApply = chain.takeRight(BlocksToKeep)

    history = applyBlock(history, fullBlocksToApply.head)
    history.bestFullBlockOpt.value.header shouldBe fullBlocksToApply.head.header
  }

  property("syncInfo()") {
    val (history, chain) = genHistory(BlocksInChain)

    val si = history.syncInfoV1.asInstanceOf[ErgoSyncInfoV1]
    si.lastHeaderIds.last shouldEqual chain.last.header.id
  }

  property("reportModifierIsValid should set isSemanticallyValid() result") {
    var history = genHistory(1)._1
    history.bestFullBlockOpt.isDefined shouldBe true

    val chain = genChain(BlocksInChain, history).tail
    chain.head.parentId shouldEqual history.bestFullBlockOpt.value.id

    chain.foreach { fullBlock =>
      history.bestHeaderOpt.foreach(b => b.id shouldEqual fullBlock.parentId)
      history.bestFullBlockOpt.foreach(b => b.header shouldBe history.bestHeaderOpt.value)

      history.isSemanticallyValid(fullBlock.header.id) shouldBe Absent
      fullBlock.blockSections.foreach(s => history.isSemanticallyValid(s.id) shouldBe Absent)

      history = applyBlock(history, fullBlock)

      history.bestFullBlockOpt.value.header shouldBe history.bestHeaderOpt.value
      history.bestHeaderOpt.value.id shouldEqual fullBlock.header.id

      history.isSemanticallyValid(fullBlock.header.id) shouldBe Unknown
      fullBlock.blockSections.foreach(s => history.isSemanticallyValid(s.id) shouldBe Unknown)

      history.reportModifierIsValid(fullBlock.header)
      fullBlock.blockSections.foreach(s => history.reportModifierIsValid(s))

      history.reportModifierIsValid(fullBlock)

      history.isSemanticallyValid(fullBlock.header.id) shouldBe Valid
      fullBlock.blockSections.foreach(s => history.isSemanticallyValid(s.id) shouldBe Valid)
    }
  }

  property("reportModifierIsInvalid should set isSemanticallyValid() result for all linked modifiers") {
    var history = genHistory(1)._1

    history.bestFullBlockOpt should not be None

    val chain = genChain(BlocksInChain, history.bestFullBlockOpt.get).tail
    (chain.head.header.parentId == Header.GenesisParentId) shouldBe false

    history = applyChain(history, chain)

    chain.reverse.foreach { fullBlock =>
      history.isSemanticallyValid(fullBlock.header.id) shouldBe Unknown
      history.isSemanticallyValid(fullBlock.adProofs.value.id) shouldBe Unknown
      history.isSemanticallyValid(fullBlock.blockTransactions.id) shouldBe Unknown


      val progressInfo = ProgressInfo[PM](Option(fullBlock.header.parentId), Seq(fullBlock), Seq.empty, Seq.empty)
      history.reportModifierIsInvalid(fullBlock.header, progressInfo)

      history.isSemanticallyValid(fullBlock.header.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.adProofs.value.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.blockTransactions.id) shouldBe Invalid
    }
  }

  property("reportModifierIsInvalid should mark invalid all forks containing this header") {
    var (history, inChain) = genHistory(2)

    val fork1 = genChain(3, history).tail
    val fork2 = genChain(3, history).tail
    fork1.head.parentId shouldEqual fork2.head.parentId

    history = applyChain(history, fork1)
    history = applyChain(history, fork2)

    val progressInfo = ProgressInfo[PM](Some(inChain.last.parentId), fork2, Seq.empty, Seq.empty)
    history.reportModifierIsInvalid(inChain.last.header, progressInfo)

    fork1.foreach { fullBlock =>
      history.isSemanticallyValid(fullBlock.header.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.adProofs.value.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.blockTransactions.id) shouldBe Invalid
    }

    fork2.foreach { fullBlock =>
      history.isSemanticallyValid(fullBlock.header.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.adProofs.value.id) shouldBe Invalid
      history.isSemanticallyValid(fullBlock.blockTransactions.id) shouldBe Invalid
    }
  }

  property("reportModifierIsInvalid should return blocks to rollback and to process") {
    var history = genHistory(3)._1
    val common = history.bestFullBlockOpt.value

    val fork1 = genChain(3, common).tail
    val fork2Tag = ExtensionCandidate(Seq(Array(0: Byte, 2: Byte) -> Array(1: Byte, 0: Byte)))
    val fork2 = genChain(2, history, extension = defaultExtension ++ fork2Tag).tail

    history = applyChain(history, fork1)
    history = applyChain(history, fork2)

    fork1.length shouldBe 3
    fork2.length shouldBe 2
    fork1.take(2).map(_.header.height) shouldBe fork2.map(_.header.height)
    fork1.head.header.id should not be fork2.head.header.id
    fork1(1).header.id should not be fork2(1).header.id
    fork2.indices.foreach { i =>
      history.bestHeaderIdAtHeight(fork2(i).header.height) shouldBe Some(fork1(i).header.id)
    }
    history.bestHeaderOpt.value shouldBe fork1.last.header

    val progressInfo = ProgressInfo[PM](Some(common.parentId), fork1, Seq.empty, Seq.empty)
    history = history.reportModifierIsInvalid(fork1.head.header, progressInfo).get._1

    history.bestHeaderOpt.value shouldBe fork2.last.header
    fork2.foreach { block =>
      history.bestHeaderIdAtHeight(block.header.height) shouldBe Some(block.header.id)
      history.isInBestChain(block.header) shouldBe true
    }
    history.isInBestChain(fork1.last.header) shouldBe false
    history.bestHeaderIdAtHeight(fork1.last.header.height) shouldBe None
    history.syncInfoV2(full = false).lastHeaders.map(_.id) shouldBe Seq(fork2.last.header.id)
    history.continuationIds(ErgoSyncInfoV2(Seq(common.header)), fork2.length + 1)
      .map(_._2) shouldBe fork2.map(_.header.id)
    history.bestFullBlockOpt.value shouldBe fork2.last
  }

  property("invalidating a header-only tip should select the other header at its height") {
    var history = genHistory(2)._1
    val common = history.bestFullBlockOpt.value.header
    val first = nextHeader(Some(common), history.difficultyCalculator, useRealTs = false)
    val second = nextHeader(Some(common), history.difficultyCalculator,
      tsOpt = Some(first.timestamp + 1), useRealTs = false)
    first.id should not be second.id

    history = history.append(first).get._1
    history = history.append(second).get._1
    history.bestHeaderOpt.value shouldBe first
    val fullBlockBefore = history.bestFullBlockIdOpt

    history = history.reportModifierIsInvalid(first,
      ProgressInfo[PM](Some(common.id), Seq.empty, Seq.empty, Seq.empty)).get._1
    history.bestHeaderOpt.value shouldBe second
    history.bestHeaderIdAtHeight(second.height) shouldBe Some(second.id)
    history.isInBestChain(second) shouldBe true
    history.bestFullBlockIdOpt shouldBe fullBlockBefore
  }

  property("invalidating a header-only best tip marks its semantic validity invalid") {
    var history = genHistory(2)._1
    val common = history.bestFullBlockOpt.value.header
    val tip = nextHeader(Some(common), history.difficultyCalculator, useRealTs = false)

    history = history.append(tip).get._1
    val child = nextHeader(Some(tip), history.difficultyCalculator, useRealTs = false)
    history.bestHeaderOpt.value shouldBe tip
    history.isSemanticallyValid(tip.id) shouldBe Unknown
    history.applicable(child) shouldBe true

    history = history.reportModifierIsInvalid(tip,
      ProgressInfo[PM](Some(common.id), Seq.empty, Seq.empty, Seq.empty)).get._1

    history.bestHeaderOpt.value shouldBe common
    history.isSemanticallyValid(tip.id) shouldBe Invalid
    history.applicable(child) shouldBe false
  }

  property("invalidating the only selected header clears its tip before an equal-score sibling") {
    var history = genHistory()._1
    val first = nextHeader(None, history.difficultyCalculator, useRealTs = false)
    val second = nextHeader(None, history.difficultyCalculator,
      tsOpt = Some(first.timestamp + 1), useRealTs = false)
    first.id should not be second.id

    history = history.append(first).get._1
    history.bestHeaderIdOpt shouldBe Some(first.id)
    history.bestFullBlockIdOpt shouldBe None

    history = history.reportModifierIsInvalid(first,
      ProgressInfo[PM](None, Seq.empty, Seq.empty, Seq.empty)).get._1
    history.bestHeaderIdOpt shouldBe None
    history.isEmpty shouldBe true
    history.isSemanticallyValid(first.id) shouldBe Invalid

    history = history.append(second).get._1
    history.bestHeaderIdOpt shouldBe Some(second.id)
    history.bestHeaderIdAtHeight(second.height) shouldBe Some(second.id)
  }

  property("invalidating the only full genesis keeps the pre-genesis full pointer") {
    var history = genHistory()._1
    val first = genChain(1, history).head
    val siblingTag = ExtensionCandidate(Seq(Array(0: Byte, 2: Byte) -> Array(1: Byte, 1: Byte)))
    val second = genChain(1, history, extension = defaultExtension ++ siblingTag).head
    first.id should not be second.id

    history = applyChain(history, Seq(first))
    history.bestHeaderIdOpt shouldBe Some(first.id)
    history.bestFullBlockIdOpt shouldBe Some(first.id)

    val (recovered, progress) = history.reportModifierIsInvalid(first.header,
      ProgressInfo[PM](Some(PreGenesisHeader.id), Seq(first), Seq.empty, Seq.empty)).get
    history = recovered
    progress.branchPoint shouldBe Some(PreGenesisHeader.id)
    progress.toRemove.map(_.id) shouldBe Seq(first.id)
    progress.toApply shouldBe Seq.empty
    history.bestHeaderIdOpt shouldBe None
    history.bestFullBlockIdOpt shouldBe Some(PreGenesisHeader.id)
    history.isSemanticallyValid(first.id) shouldBe Invalid

    history = applyChain(history, Seq(second))
    history.bestHeaderIdOpt shouldBe Some(second.id)
    history.bestFullBlockIdOpt shouldBe Some(second.id)
  }

  property("invalidating full genesis selects a previously received full sibling") {
    var history = genHistory()._1
    val firstChain = genChain(2, history)
    val first = firstChain.head
    val siblingTag = ExtensionCandidate(Seq(Array(0: Byte, 2: Byte) -> Array(2: Byte, 1: Byte)))
    val second = genChain(1, history, extension = defaultExtension ++ siblingTag).head
    first.id should not be second.id

    history = applyChain(history, firstChain :+ second)
    history.bestHeaderIdOpt shouldBe Some(firstChain.last.id)
    history.bestFullBlockIdOpt shouldBe Some(firstChain.last.id)

    val (recovered, progress) = history.reportModifierIsInvalid(first.header,
      ProgressInfo[PM](Some(PreGenesisHeader.id), firstChain, Seq.empty, Seq.empty)).get
    history = recovered
    progress.branchPoint shouldBe Some(PreGenesisHeader.id)
    progress.toRemove.map(_.id) shouldBe firstChain.map(_.id)
    progress.toApply.map(_.id) shouldBe Seq(second.id)
    history.bestHeaderIdOpt shouldBe Some(second.id)
    history.bestFullBlockIdOpt shouldBe Some(second.id)
    history.bestHeaderIdAtHeight(second.header.height) shouldBe Some(second.id)
    history.isSemanticallyValid(first.id) shouldBe Invalid
  }

  property("invalidating a retained-floor full block clears its selected full tip") {
    var history = genHistory(minFullHeight = Some(3))._1
    val chain = genChain(3, history)
    history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    history = applyBlock(history, chain.last)
    history.bestFullBlockIdOpt shouldBe Some(chain.last.id)

    val (recovered, progress) = history.reportModifierIsInvalid(chain.last.header,
      ProgressInfo[PM](Some(chain(1).id), Seq(chain.last), Seq.empty, Seq.empty)).get
    history = recovered
    progress.toRemove.map(_.id) shouldBe Seq(chain.last.id)
    history.bestFullBlockIdOpt shouldBe None
    history.bestHeaderIdOpt shouldBe Some(chain(1).id)
  }

  property("invalidating genesis with a pruned full prefix clears the full pointer") {
    var history = genHistory(minFullHeight = Some(3))._1
    val chain = genChain(4, history)
    history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    val retained = chain.drop(2)
    history = applyChain(history, retained)
    history.bestFullBlockIdOpt shouldBe Some(retained.last.id)
    history.getFullBlock(chain.head.header) shouldBe None

    val (recovered, progress) = history.reportModifierIsInvalid(chain.head.header,
      ProgressInfo[PM](Some(PreGenesisHeader.id), retained, Seq.empty, Seq.empty)).get
    history = recovered
    progress.branchPoint shouldBe Some(PreGenesisHeader.id)
    progress.toRemove.map(_.id) shouldBe retained.map(_.id)
    history.bestHeaderIdOpt shouldBe None
    history.bestFullBlockIdOpt shouldBe None
  }

  for (invalidatedIndex <- Seq(0, 1)) {
    property(s"invalidating retained-floor full block $invalidatedIndex keeps only valid full ancestors") {
      var history = genHistory(minFullHeight = Some(3))._1
      val chain = genChain(4, history)
      history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
      val retained = chain.drop(2)
      history = applyChain(history, retained)
      history.getFullBlock(chain(1).header) shouldBe None
      retained.foreach(block => history.getFullBlock(block.header).map(_.id) shouldBe Some(block.id))
      history.bestFullBlockIdOpt shouldBe Some(retained.last.id)

      val invalidated = retained.drop(invalidatedIndex)
      val (recovered, progress) = history.reportModifierIsInvalid(invalidated.head.header,
        ProgressInfo[PM](Some(invalidated.head.parentId), invalidated, Seq.empty, Seq.empty)).get
      history = recovered

      progress.toRemove.map(_.id) shouldBe invalidated.map(_.id)
      progress.toApply shouldBe Seq.empty
      invalidated.foreach(block => history.isSemanticallyValid(block.id) shouldBe Invalid)
      history.bestHeaderIdOpt shouldBe Some(invalidated.head.parentId)
      if (invalidatedIndex == 0) {
        progress.branchPoint shouldBe Some(PreGenesisHeader.id)
        history.bestFullBlockIdOpt shouldBe None
      } else {
        progress.branchPoint shouldBe Some(retained.head.id)
        history.bestFullBlockIdOpt shouldBe Some(retained.head.id)
        history.isSemanticallyValid(retained.head.id) should not be Invalid
      }
    }
  }

  property("successive invalidations retain a third valid sibling at the same height") {
    var history = genHistory(2)._1
    val common = history.bestFullBlockOpt.value
    val siblings = (0 until 3).map { i =>
      val minerTag = ExtensionCandidate(Seq(Array(0: Byte, 2: Byte) -> Array(i.toByte, 0.toByte)))
      nextBlock(Some(common), common.blockTransactions.txs, defaultExtension ++ minerTag)
    }
    siblings.map(_.header.id).distinct.size shouldBe 3

    history = applyChain(history, siblings.take(2))
    history = history.append(siblings(2).header).get._1
    history.bestHeaderIdOpt shouldBe Some(siblings.head.id)
    history.bestFullBlockIdOpt shouldBe Some(siblings.head.id)

    history = history.reportModifierIsInvalid(siblings.head.header,
      ProgressInfo[PM](Some(common.id), Seq.empty, Seq.empty, Seq.empty)).get._1
    history.isSemanticallyValid(siblings.head.id) shouldBe Invalid
    history.bestHeaderIdOpt shouldBe Some(siblings(1).id)
    history.bestFullBlockIdOpt shouldBe Some(siblings(1).id)

    history = applyChain(history, Seq(siblings(2)))
    history.bestFullBlockIdOpt shouldBe Some(siblings(1).id)

    history = history.reportModifierIsInvalid(siblings(1).header,
      ProgressInfo[PM](Some(common.id), Seq.empty, Seq.empty, Seq.empty)).get._1
    history.bestFullBlockIdOpt shouldBe Some(siblings(2).id)
    history.bestHeaderIdOpt shouldBe Some(siblings(2).id)
  }

  property("reportModifierIsInvalid for non-last block in best chain without better forks") {
    var (history, chain) = genHistory(BlocksInChain)

    history.bestFullBlockOpt.value.header shouldBe history.bestHeaderOpt.value
    history.bestHeaderOpt.value shouldEqual chain.last.header

    val invalidChain = chain.takeRight(2)

    val progressInfo = ProgressInfo[PM](Some(invalidChain.head.parentId), invalidChain, Seq.empty, Seq.empty)
    val report = history.reportModifierIsInvalid(invalidChain.head.header, progressInfo).get
    history = report._1
    val processInfo = report._2
    processInfo.toApply.isEmpty shouldBe true
    processInfo.branchPoint.value shouldEqual invalidChain.head.header.parentId
    processInfo.toRemove shouldEqual invalidChain

    history.bestFullBlockOpt.value.header shouldBe history.bestHeaderOpt.value
    history.bestHeaderOpt.value.id shouldEqual invalidChain.head.parentId
  }

  property("Report invalid for best full block") {
    val (history, chain) = genHistory(BlocksInChain)

    chain.takeRight(BlocksToKeep - 2).reverse.foreach { fullBlock =>
      history.bestFullBlockOpt.value.header shouldBe history.bestHeaderOpt.value
      history.bestHeaderOpt.value shouldEqual fullBlock.header

      val parentHeader = history.typedModifierById[Header](fullBlock.header.parentId).value
      history.contains(parentHeader.transactionsId) shouldBe true
      history.contains(parentHeader.ADProofsId) shouldBe true

      val progressInfo = ProgressInfo[PM](Some(parentHeader.id), Seq(fullBlock), Seq.empty, Seq.empty)
      val (repHistory, _) = history.reportModifierIsInvalid(fullBlock.blockTransactions, progressInfo).get
      repHistory.bestFullBlockOpt.value.header shouldBe history.bestHeaderOpt.value
      repHistory.bestHeaderOpt.value shouldBe parentHeader
    }
  }

  property("prune old blocks test") {
    val blocksToPrune = 20

    val (history, chain) = genHistory(BlocksToKeep + blocksToPrune + 1)

    history.bestHeaderOpt.value shouldBe chain.last.header
    history.bestFullBlockOpt.value.header shouldBe chain.last.header

    //genesis block is not pruned
    chain.take(blocksToPrune).tail.foreach { b =>
      history.modifierById(b.header.transactionsId) shouldBe None
      history.modifierById(b.header.ADProofsId) shouldBe None
    }

    chain.takeRight(BlocksToKeep).foreach { b =>
      history.modifierById(b.header.transactionsId).isDefined shouldBe true
      history.modifierById(b.header.ADProofsId).isDefined shouldBe true
    }
  }

  property("prune blocks applied together with the first full block") {
    val votingLength = 4
    var history = genHistory(votingLength = Some(votingLength))._1
    history.bestFullBlockOpt shouldBe None

    val blocksToPrune = 7
    val chain = genChain(BlocksToKeep + blocksToPrune)

    val firstBatch = chain.dropRight(2) // heights 1..16
    val next       = chain.init.last // height 17

    def sectionIds(bs: Seq[ErgoFullBlock]) = bs.flatMap(_.header.sectionIds.map(_._2))
    def stored(bs: Seq[ErgoFullBlock])     = sectionIds(bs).filter(history.contains)
    def missing(bs: Seq[ErgoFullBlock])    = sectionIds(bs).filterNot(history.contains)

    history = applyHeaderChain(history, HeaderChain(chain.map(_.header)))
    history.bestHeaderOpt.value shouldBe chain.last.header
    history.bestFullBlockOpt shouldBe None

    // Append heights 2..16 before the first full block (height 1) arrives
    firstBatch.tail.foreach { b =>
      history = applyBlock(history, b)
    }
    history.bestFullBlockOpt shouldBe None

    // Applying height 1 queues heights 1..16 for state application without pruning them yet
    history = applyBlock(history, firstBatch.head)
    history.bestFullBlockOpt.value.header shouldBe firstBatch.last.header
    missing(firstBatch) shouldBe empty

    // Next block (height 17): h = 7 > votingLength (4), so the floor rounds down to epoch start 4 and prunes 1..3
    history = applyBlock(history, next)
    history.bestFullBlockOpt.value.header shouldBe next.header
    val (prunedAtNext, keptAtNext) = chain.init.splitAt(votingLength - 1)
    stored(prunedAtNext) shouldBe empty
    missing(keptAtNext) shouldBe empty

    // Next block (height 18): h = 8 reaches the next epoch start, so the floor jumps 4 -> 8 and prunes 4..7
    history = applyBlock(history, chain.last)
    history.bestFullBlockOpt.value.header shouldBe chain.last.header
    val (prunedAtLast, keptAtLast) = chain.splitAt(blocksToPrune)
    stored(prunedAtLast) shouldBe empty
    missing(keptAtLast) shouldBe empty
  }

  property("process fork from genesis") {
    var (history, c) = genHistory(1)
    val genesis = c.head
    val fork1 = genChain(1, history.bestFullBlockOpt.value).tail
    val fork2 = genChain(2, history.bestFullBlockOpt.value).tail

    history = applyChain(history, fork1)
    history.bestHeaderOpt.value shouldBe fork1.last.header

    history = applyChain(history, fork2.dropRight(1))
    val lastBlock = fork2.last
    history = history.append(lastBlock.header).get._1
      .append(lastBlock.blockTransactions).get._1
      .append(lastBlock.extension).get._1

    val changes = history.append(lastBlock.adProofs.value).get
    history = changes._1
    history.bestHeaderOpt.value shouldBe fork2.last.header

    val processInfo = changes._2
    processInfo.branchPoint.get shouldEqual genesis.id
    processInfo.toRemove should contain theSameElementsAs fork1
    processInfo.toApply should contain theSameElementsAs fork2

  }

  property("process fork from existing chain") {
    var history = genHistory(BlocksInChain)._1

    history.bestFullBlockOpt.isDefined should not be None
    forAll(smallPositiveInt) { forkLength: Int =>
      whenever(forkLength > 0) {
        val branchPoint = history.bestFullBlockOpt.value
        val fork1 = genChain(forkLength, branchPoint).tail
        val fork2 = genChain(forkLength + 1, branchPoint).tail

        history = applyChain(history, fork1)
        history.bestHeaderOpt.value shouldBe fork1.last.header

        history = applyChain(history, fork2.dropRight(1))
        val lastBlock = fork2.last
        history = history.append(lastBlock.header).get._1
          .append(lastBlock.extension).get._1
          .append(lastBlock.blockTransactions).get._1

        val changes = history.append(lastBlock.adProofs.value).get
        history = changes._1
        history.bestHeaderOpt.value shouldBe fork2.last.header

        val processInfo = changes._2
        processInfo.branchPoint.value shouldEqual branchPoint.id
        processInfo.toRemove should contain theSameElementsAs fork1
        processInfo.toApply should contain theSameElementsAs fork2
      }
    }
  }

  property("Appended full blocks to best chain in full history") {
    var history = genHistory(1)._1
    history.bestFullBlockOpt.nonEmpty shouldBe true

    val chain = genChain(BlocksInChain, history).tail
    chain.foreach { fullBlock =>
      val startFullBlock = history.bestFullBlockOpt.value
      val header = fullBlock.header
      val txs = fullBlock.blockTransactions
      val proofs = fullBlock.adProofs.value
      val extension = fullBlock.extension
      history.contains(header) shouldBe false
      history.contains(txs) shouldBe false
      history.contains(proofs) shouldBe false
      history.contains(extension) shouldBe false
      history.applicable(header) shouldBe true
      history.applicable(proofs) shouldBe false
      history.applicable(txs) shouldBe false
      history.applicable(extension) shouldBe false

      history = history.append(header).get._1

      history.contains(header) shouldBe true
      history.contains(txs) shouldBe false
      history.contains(proofs) shouldBe false
      history.contains(extension) shouldBe false
      history.applicable(header) shouldBe false
      history.applicable(proofs) shouldBe true
      history.applicable(txs) shouldBe true
      history.applicable(extension) shouldBe true
      history.bestHeaderOpt.get shouldBe header
      history.bestFullBlockOpt.get shouldBe startFullBlock

      history = history.append(txs).get._1

      history.contains(header) shouldBe true
      history.contains(txs) shouldBe true
      history.contains(proofs) shouldBe false
      history.contains(extension) shouldBe false
      history.applicable(header) shouldBe false
      history.applicable(proofs) shouldBe true
      history.applicable(extension) shouldBe true
      history.applicable(txs) shouldBe false
      history.bestHeaderOpt.get shouldBe header
      history.bestFullBlockOpt.get shouldBe startFullBlock

      history = history.append(proofs).get._1
      history = history.append(extension).get._1

      history.contains(header) shouldBe true
      history.contains(txs) shouldBe true
      history.contains(proofs) shouldBe true
      history.contains(extension) shouldBe true
      history.applicable(header) shouldBe false
      history.applicable(proofs) shouldBe false
      history.applicable(extension) shouldBe false
      history.applicable(txs) shouldBe false
      history.bestHeaderOpt.value shouldBe header
      history.bestFullBlockOpt.value shouldBe fullBlock
    }
  }

  property("header whose parent is keepVersions or more below the best full block is rejected") {
    // keepVersions controls rollback depth; use a small value (3) to keep the test fast.
    // hdrTooOld fires when fullBlockHeight - parentHeight >= keepVersions.
    val kv = 3
    val inHistory = generateHistory(verifyTransactions = true, StateType.Digest, PoPoWBootstrap = false,
      blocksToKeep = kv + 2, keepVersions = kv)
    inHistory.writeMinimalFullBlockHeight(GenesisHeight)
    inHistory.isHeadersChainSyncedVar = true

    // Apply kv + 1 = 4 full blocks: fullBlockHeight = 4, keepVersions = 3.
    val chain = genChain(kv + 1, inHistory)
    val history = applyChain(inHistory, chain)

    history.fullBlockHeight shouldBe (kv + 1)
    chain.head.header.height shouldBe GenesisHeight

    // Fork from chain.head (height 1). parentHeight = 1.
    // fullBlockHeight - parentHeight = 4 - 1 = 3, which is NOT < keepVersions (3).
    // => hdrTooOld validation rule fires and the header must be rejected.
    val tooDeepHeader = genChain(1, chain.head).tail.head.header // chain.head is head; tail holds the new fork block

    val rejection = history.append(tooDeepHeader)
    rejection.isFailure shouldBe true
    // the validation error carries no rule id, so the rule is identified by its message
    rejection.failed.get.getMessage should include("older than current height minus")

    // Control: fork from the height-2 block. parentHeight = 2.
    // fullBlockHeight - parentHeight = 4 - 2 = 2, which is < keepVersions (3), so the header is accepted.
    val deepEnoughHeader = genChain(1, chain(1)).tail.head.header
    history.append(deepEnoughHeader).isSuccess shouldBe true

    history.bestFullBlockOpt.value shouldBe chain.last
  }

  property("reportModifierIsInvalid selects surviving best header by cumulative score across height differences") {
    val initialDiff = BigInt(1000000L)
    var history = generateHistory(
      verifyTransactions = true,
      StateType.Digest,
      PoPoWBootstrap = false,
      blocksToKeep = 100,
      epochLength = 2,
      useLastEpochs = 2,
      initialDiffOpt = Some(initialDiff)
    )

    def appendForkHeader(prev: Option[Header], ts: Long, tag: Byte): Header = {
      val nBits = prev
        .map(p => DifficultySerializer.encodeCompactBits(history.requiredDifficultyAfter(p)))
        .getOrElse(DifficultySerializer.encodeCompactBits(initialDiff))
      val extHash = Digest32 @@ Array.fill(32)(tag)
      val header = nextHeader(prev, history.difficultyCalculator, extensionHash = extHash,
        tsOpt = Some(ts), diffBitsOpt = Some(nBits), useRealTs = false)
      history = history.append(header).get._1
      header
    }

    val baseTs = System.currentTimeMillis() - 10000000L
    val g = appendForkHeader(None, baseTs, 0)

    // Slow fork B: 480s epoch (h2->h4 vs desired 240s) lowers difficulty at h5 (~500k) and h7.
    val b2 = appendForkHeader(Some(g), baseTs + 1000L, 1)
    val b3 = appendForkHeader(Some(b2), b2.timestamp + 240000L, 1)
    val b4 = appendForkHeader(Some(b3), b3.timestamp + 240000L, 1)
    val b5 = appendForkHeader(Some(b4), b4.timestamp + 240000L, 1)
    val b6 = appendForkHeader(Some(b5), b5.timestamp + 240000L, 1)
    val b7 = appendForkHeader(Some(b6), b6.timestamp + 240000L, 1)
    val b8 = appendForkHeader(Some(b7), b7.timestamp + 240000L, 1)

    // Fast fork A: 80s epoch (h2->h4 vs desired 240s) raises difficulty at h5 (~3M).
    val a2 = appendForkHeader(Some(g), baseTs + 1000L, 2)
    val a3 = appendForkHeader(Some(a2), a2.timestamp + 40000L, 2)
    val a4 = appendForkHeader(Some(a3), a3.timestamp + 40000L, 2)
    val a5 = appendForkHeader(Some(a4), a4.timestamp + 40000L, 2)
    val a6 = appendForkHeader(Some(a5), a5.timestamp + 40000L, 2)
    val c7 = appendForkHeader(Some(a6), a6.timestamp + 40000L, 3)

    // Confirm genuine difficulty and score divergence across the epoch boundary.
    a5.requiredDifficulty should be > b5.requiredDifficulty
    val scoreA4 = history.scoreOf(a4.id).value
    val scoreA6 = history.scoreOf(a6.id).value
    val scoreB8 = history.scoreOf(b8.id).value
    scoreA6 should be > scoreB8
    scoreB8 should be > scoreA4

    // Before invalidation, c7 (height 7) is best header even though b8 sits above it at height 8.
    history.bestHeaderIdOpt shouldBe Some(c7.id)
    history.headersHeight shouldBe c7.height

    // Case 1: invalidating c7 leaves shorter-but-heavier a6 (height 6) vs taller-but-lighter b8 (height 8).
    // Recovery must select a6 by cumulative score rather than taller b8.
    history = history.reportModifierIsInvalid(
      c7,
      ProgressInfo[PM](Some(a6.id), Seq.empty, Seq.empty, Seq.empty)
    ).get._1
    history.bestHeaderIdOpt shouldBe Some(a6.id)
    history.headersHeight shouldBe a6.height

    // Case 2: invalidating a5 (and its descendant a6) leaves a4 (height 4) vs taller b8 (height 8,
    // stored above old headersHeight=6) with score(b8) > score(a4). Recovery must scan above old
    // headersHeight, select b8, and rewrite per-height best-chain rows down to genesis.
    history = history.reportModifierIsInvalid(
      a5,
      ProgressInfo[PM](Some(a4.id), Seq.empty, Seq.empty, Seq.empty)
    ).get._1
    history.bestHeaderIdOpt shouldBe Some(b8.id)
    history.headersHeight shouldBe b8.height
    Seq(b2, b3, b4, b5, b6, b7, b8).foreach { bh =>
      history.bestHeaderIdAtHeight(bh.height) shouldBe Some(bh.id)
      history.isInBestChain(bh.id) shouldBe true
    }
    history.isInBestChain(c7.id) shouldBe false
    history.isInBestChain(a6.id) shouldBe false
    history.isInBestChain(a5.id) shouldBe false
  }

  private case class EpochDivergentFullForks(
    history: ErgoHistory,
    genesis: ErgoFullBlock,
    slowChain: Seq[ErgoFullBlock],
    fastChain: Seq[ErgoFullBlock],
    fastTip: ErgoFullBlock
  )

  private def buildEpochDivergentFullForks(appendFastTipHeader: Boolean): EpochDivergentFullForks = {
    val initialDiff = BigInt(1000000L)
    var history = generateHistory(
      verifyTransactions = true,
      StateType.Digest,
      PoPoWBootstrap = false,
      blocksToKeep = 100,
      epochLength = 2,
      useLastEpochs = 2,
      initialDiffOpt = Some(initialDiff)
    )
    history.writeMinimalFullBlockHeight(GenesisHeight)
    history.isHeadersChainSyncedVar = true

    val baseTxs = genChain(1).head.blockTransactions.txs

    def makeForkBlock(prev: Option[ErgoFullBlock], ts: Long, tag: Byte): ErgoFullBlock = {
      val tagExt = defaultExtension ++ ExtensionCandidate(Seq(Array(0: Byte, 2: Byte) -> Array(tag, 0: Byte)))
      val seed = nextBlock(prev, baseTxs, tagExt)
      val nBits = prev
        .map(p => DifficultySerializer.encodeCompactBits(history.requiredDifficultyAfter(p.header)))
        .getOrElse(DifficultySerializer.encodeCompactBits(initialDiff))
      powScheme.proveBlock(
        prev.map(_.header),
        Header.InitialVersion,
        nBits,
        seed.header.stateRoot,
        seed.adProofs.get.proofBytes,
        seed.blockTransactions.txs,
        ts,
        ExtensionCandidate(seed.extension.fields),
        seed.header.votes,
        defaultMinerSecretNumber
      ).get
    }

    def appendForkBlockHeader(prev: Option[ErgoFullBlock], ts: Long, tag: Byte): ErgoFullBlock = {
      val block = makeForkBlock(prev, ts, tag)
      history = history.append(block.header).get._1
      block
    }

    val baseTs = System.currentTimeMillis() - 10000000L
    val g = appendForkBlockHeader(None, baseTs, 0)

    // Slow fork B: 480s epoch (h2->h4 vs desired 240s) lowers difficulty at h5 and h7.
    val b2 = appendForkBlockHeader(Some(g), baseTs + 1000L, 1)
    val b3 = appendForkBlockHeader(Some(b2), b2.header.timestamp + 240000L, 1)
    val b4 = appendForkBlockHeader(Some(b3), b3.header.timestamp + 240000L, 1)
    val b5 = appendForkBlockHeader(Some(b4), b4.header.timestamp + 240000L, 1)
    val b6 = appendForkBlockHeader(Some(b5), b5.header.timestamp + 240000L, 1)
    val b7 = appendForkBlockHeader(Some(b6), b6.header.timestamp + 240000L, 1)
    val b8 = appendForkBlockHeader(Some(b7), b7.header.timestamp + 240000L, 1)
    val slowChain = Seq(b2, b3, b4, b5, b6, b7, b8)

    // Fast fork A: 80s epoch (h2->h4 vs desired 240s) raises difficulty at h5.
    val a2 = appendForkBlockHeader(Some(g), baseTs + 1000L, 2)
    val a3 = appendForkBlockHeader(Some(a2), a2.header.timestamp + 40000L, 2)
    val a4 = appendForkBlockHeader(Some(a3), a3.header.timestamp + 40000L, 2)
    val a5 = appendForkBlockHeader(Some(a4), a4.header.timestamp + 40000L, 2)
    val a6 = appendForkBlockHeader(Some(a5), a5.header.timestamp + 40000L, 2)
    val fastChain = Seq(a2, a3, a4, a5, a6)

    val c7 = makeForkBlock(Some(a6), a6.header.timestamp + 40000L, 3)
    if (appendFastTipHeader) {
      history = history.append(c7.header).get._1
    }

    a5.header.requiredDifficulty should be > b5.header.requiredDifficulty
    history.scoreOf(a6.id).value should be > history.scoreOf(b8.id).value
    history.scoreOf(b8.id).value should be > history.scoreOf(a5.id).value
    history.scoreOf(b8.id).value should be > history.scoreOf(a4.id).value

    EpochDivergentFullForks(history, g, slowChain, fastChain, c7)
  }

  property("updateStorage allows applying a taller-but-lighter best full chain") {
    val fixture = buildEpochDivergentFullForks(appendFastTipHeader = false)
    var history = fixture.history
    try {
      val a6 = fixture.fastChain.last
      val b8 = fixture.slowChain.last

      history.bestHeaderIdOpt shouldBe Some(a6.id)
      history.headersHeight shouldBe a6.header.height

      // Full blocks on slow fork B reach height 8 > headersHeight (6) while score(b8) < score(a6).
      history = applyChain(history, fixture.genesis +: fixture.slowChain)

      history.bestFullBlockIdOpt shouldBe Some(b8.id)
      history.bestFullBlockOpt.value shouldBe b8
      history.fullBlockHeight shouldBe b8.header.height
      history.bestHeaderIdOpt shouldBe Some(a6.id)
      history.headersHeight shouldBe a6.header.height
      history.fullBlockHeight should be > history.headersHeight
    } finally {
      history.closeStorage()
    }
  }

  property("updateStorage rejects a best full block exceeding best header score without updating best full pointer") {
    val fixture = buildEpochDivergentFullForks(appendFastTipHeader = false)
    var history = fixture.history
    try {
      val b8 = fixture.slowChain.last
      val Seq(a2, a3, a4, a5, a6) = fixture.fastChain

      // Simulate a stale lighter BestHeaderKey (as persisted by pre-fix height-based invalidation).
      val bestHeaderKey = ByteArrayWrapper(Array.fill(HashLength)(Header.modifierTypeId))
      history.historyStorage.insert(Array(bestHeaderKey -> idToBytes(b8.id)), BlockSection.emptyArray).get
      history.bestHeaderIdOpt shouldBe Some(b8.id)
      history.headersHeight shouldBe b8.header.height

      history = applyChain(history, fixture.genesis +: fixture.slowChain)
      history.bestFullBlockIdOpt shouldBe Some(b8.id)

      // Apply full blocks a2..a5 (score(a5) < score(b8)) and partial sections of a6 (height 6 < 8, score(a6) > score(b8)).
      history = applyChain(history, Seq(a2, a3, a4, a5))
      history.bestFullBlockIdOpt shouldBe Some(b8.id)
      history = history.append(a6.blockTransactions).get._1
      history = history.append(a6.extension).get._1
      history.bestFullBlockIdOpt shouldBe Some(b8.id)

      // Completing a6 proposes a best full block whose score exceeds bestHeaderScore(b8).
      // updateStorage must reject it before mutating storage or BestFullBlockKey.
      val finalSection = a6.adProofs.value
      val rejected = history.append(finalSection)
      rejected.isFailure shouldBe true
      rejected.failed.get.getMessage should include("Best header score")
      history.bestFullBlockIdOpt shouldBe Some(b8.id)
      history.bestFullBlockOpt.value shouldBe b8
      history.contains(finalSection.id) shouldBe false
      FullBlockProcessor.isInBestFullChain(history.historyStorage, a6.id) shouldBe false
      FullBlockProcessor.isInBestFullChain(history.historyStorage, b8.id) shouldBe true

      // Once a higher-scoring header reconciles BestHeaderKey, the previously rejected section applies cleanly.
      history = history.append(fixture.fastTip.header).get._1
      history.bestHeaderIdOpt shouldBe Some(fixture.fastTip.id)
      history = history.append(finalSection).get._1
      history.bestFullBlockIdOpt shouldBe Some(a6.id)
      history.bestFullBlockOpt.value shouldBe a6
    } finally {
      history.closeStorage()
    }
  }

  property("reportModifierIsInvalid on best full block preserves shorter-but-heavier surviving header fork") {
    // Subcase 1: best full block is on taller-but-lighter fork B (b8) while shorter-but-heavier fork A (a6) is best header.
    val fixture1 = buildEpochDivergentFullForks(appendFastTipHeader = false)
    var history1 = fixture1.history
    try {
      val a6 = fixture1.fastChain.last
      val b7 = fixture1.slowChain.init.last
      val b8 = fixture1.slowChain.last

      history1 = applyChain(history1, fixture1.genesis +: fixture1.slowChain)
      history1.bestHeaderIdOpt shouldBe Some(a6.id)
      history1.bestFullBlockIdOpt shouldBe Some(b8.id)

      val (recovered1, progress1) = history1.reportModifierIsInvalid(
        b8.blockTransactions,
        ProgressInfo[PM](Some(b7.id), Seq(b8), Seq.empty, Seq.empty)
      ).get
      history1 = recovered1
      progress1.branchPoint shouldBe Some(b7.id)
      progress1.toRemove.map(_.id) shouldBe Seq(b8.id)
      progress1.toApply shouldBe empty
      history1.bestHeaderIdOpt shouldBe Some(a6.id)
      history1.headersHeight shouldBe a6.header.height
      history1.bestFullBlockIdOpt shouldBe Some(b7.id)
      history1.bestFullBlockOpt.value shouldBe b7
      history1.isInBestChain(a6.id) shouldBe true
      FullBlockProcessor.isInBestFullChain(history1.historyStorage, b7.id) shouldBe true
      FullBlockProcessor.isInBestFullChain(history1.historyStorage, b8.id) shouldBe false
      history1.isSemanticallyValid(b8.id) shouldBe Invalid
    } finally {
      history1.closeStorage()
    }

    // Subcase 2: best full block and best header are c7 (height 7 on a6) while taller-but-lighter b2..b8 headers exist.
    val fixture2 = buildEpochDivergentFullForks(appendFastTipHeader = true)
    var history2 = fixture2.history
    try {
      val a6 = fixture2.fastChain.last
      val c7 = fixture2.fastTip

      history2 = applyChain(history2, fixture2.genesis +: (fixture2.fastChain :+ c7))
      history2.bestHeaderIdOpt shouldBe Some(c7.id)
      history2.bestFullBlockIdOpt shouldBe Some(c7.id)

      val (recovered2, progress2) = history2.reportModifierIsInvalid(
        c7.blockTransactions,
        ProgressInfo[PM](Some(a6.id), Seq(c7), Seq.empty, Seq.empty)
      ).get
      history2 = recovered2
      progress2.branchPoint shouldBe Some(a6.id)
      progress2.toRemove.map(_.id) shouldBe Seq(c7.id)
      progress2.toApply shouldBe empty
      history2.bestHeaderIdOpt shouldBe Some(a6.id)
      history2.headersHeight shouldBe a6.header.height
      history2.bestFullBlockIdOpt shouldBe Some(a6.id)
      history2.bestFullBlockOpt.value shouldBe a6
      fixture2.fastChain.foreach { b =>
        history2.bestHeaderIdAtHeight(b.header.height) shouldBe Some(b.id)
        FullBlockProcessor.isInBestFullChain(history2.historyStorage, b.id) shouldBe true
      }
      history2.isInBestChain(c7.id) shouldBe false
      FullBlockProcessor.isInBestFullChain(history2.historyStorage, c7.id) shouldBe false
      history2.isSemanticallyValid(c7.id) shouldBe Invalid
    } finally {
      history2.closeStorage()
    }
  }

  property("reportModifierIsInvalid continues past minScanHeight when fork row has multiple valid headers") {
    val initialDiff = BigInt(1000000L)
    val forkWindow = 2
    var history = generateHistory(
      verifyTransactions = true,
      StateType.Digest,
      PoPoWBootstrap = false,
      blocksToKeep = 100,
      keepVersions = forkWindow,
      epochLength = forkWindow,
      useLastEpochs = 2,
      initialDiffOpt = Some(initialDiff)
    )
    try {
      def appendForkHeader(prev: Option[Header], ts: Long, tag: Byte): Header = {
        val nBits = prev
          .map(p => DifficultySerializer.encodeCompactBits(history.requiredDifficultyAfter(p)))
          .getOrElse(DifficultySerializer.encodeCompactBits(initialDiff))
        val extHash = Digest32 @@ Array.fill(32)(tag)
        val header = nextHeader(prev, history.difficultyCalculator, extensionHash = extHash,
          tsOpt = Some(ts), diffBitsOpt = Some(nBits), useRealTs = false)
        history = history.append(header).get._1
        header
      }

      val baseTs = System.currentTimeMillis() - 10000000L
      val g = appendForkHeader(None, baseTs, 0)

      // Slow fork B (90s blocks vs 60s desired) lowers difficulty at h5..h9 so
      // score(b8) < score(a6) < score(b9).
      val b2 = appendForkHeader(Some(g), baseTs + 90000L, 1)
      val b3 = appendForkHeader(Some(b2), b2.timestamp + 90000L, 1)
      val b4 = appendForkHeader(Some(b3), b3.timestamp + 90000L, 1)
      val b5 = appendForkHeader(Some(b4), b4.timestamp + 90000L, 1)
      val b6 = appendForkHeader(Some(b5), b5.timestamp + 90000L, 1)
      val b7 = appendForkHeader(Some(b6), b6.timestamp + 90000L, 1)
      val b8 = appendForkHeader(Some(b7), b7.timestamp + 90000L, 1)
      val b9 = appendForkHeader(Some(b8), b8.timestamp + 90000L, 1)

      // Sibling d7 at height 7 (= minScanHeight = 9 - 2) creates a second valid header on the
      // minScanHeight row with score(d7) = score(b7) < score(b8), so neither header at height 7
      // beats bestOpt(b8) and continuation past minScanHeight depends on needValidCount.
      val d7 = appendForkHeader(Some(b6), b6.timestamp + 90000L, 4)

      // Fast fork A (50s blocks) raises difficulty at h5..h6 so score(b8) < score(a6) < score(b9),
      // placing the heavier surviving tip a6 (height 6) strictly below minScanHeight (height 7).
      val a2 = appendForkHeader(Some(g), baseTs + 1000L, 2)
      val a3 = appendForkHeader(Some(a2), a2.timestamp + 50000L, 2)
      val a4 = appendForkHeader(Some(a3), a3.timestamp + 50000L, 2)
      val a5 = appendForkHeader(Some(a4), a4.timestamp + 50000L, 2)
      val a6 = appendForkHeader(Some(a5), a5.timestamp + 50000L, 2)

      val minScanHeight = b9.height - forkWindow
      minScanHeight should be > GenesisHeight
      a6.height should be < minScanHeight
      history.bestHeaderIdOpt shouldBe Some(b9.id)
      history.headersHeight shouldBe b9.height
      history.headerIdsAtHeight(minScanHeight) should contain allOf (b7.id, d7.id)
      history.headerIdsAtHeight(minScanHeight).size shouldBe 2

      val scoreB7 = history.scoreOf(b7.id).value
      val scoreD7 = history.scoreOf(d7.id).value
      val scoreB8 = history.scoreOf(b8.id).value
      val scoreA6 = history.scoreOf(a6.id).value
      val scoreB9 = history.scoreOf(b9.id).value
      scoreB9 should be > scoreA6
      scoreA6 should be > scoreB8
      scoreB8 should be > scoreB7
      scoreB8 should be > scoreD7

      history = history.reportModifierIsInvalid(
        b9,
        ProgressInfo[PM](Some(b8.id), Seq.empty, Seq.empty, Seq.empty)
      ).get._1

      history.bestHeaderIdOpt shouldBe Some(a6.id)
      history.headersHeight shouldBe a6.height
      Seq(a2, a3, a4, a5, a6).foreach { ah =>
        history.bestHeaderIdAtHeight(ah.height) shouldBe Some(ah.id)
        history.isInBestChain(ah.id) shouldBe true
      }
      history.isInBestChain(b9.id) shouldBe false
      history.isInBestChain(b8.id) shouldBe false
      history.isSemanticallyValid(b9.id) shouldBe Invalid
    } finally {
      history.closeStorage()
    }
  }

}
