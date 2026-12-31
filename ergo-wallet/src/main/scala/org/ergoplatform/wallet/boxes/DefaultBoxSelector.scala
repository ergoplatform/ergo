package org.ergoplatform.wallet.boxes

import org.ergoplatform.sdk.wallet.{AssetUtils, TokensMap}
import org.ergoplatform.sdk.wallet.Constants.MaxAssetsPerBox
import org.ergoplatform.wallet.boxes.BoxSelector.BoxSelectionError
import org.ergoplatform.wallet.transactions.TransactionBuilder._
import org.ergoplatform.{ErgoBoxAssets, ErgoBoxAssetsHolder}
import scorex.util.ModifierId
import sigma.data.SigmaConstants.MaxBoxSize

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * Default implementation of the box selector. It simply picks boxes till sum of their monetary values
  * meets target Ergo balance, then it checks which assets are not fulfilled and adds boxes till target
  * asset values are met.
  *
  * @param reemissionDataOpt - reemission parameters, if wallet is checking re-emission rules
  * @param changeBySize      - whether to split assets and ERG between change boxes by size of the boxes. Otherwise,
  *                            there are up to `MaxAssetsPerBox` assets in a box and ERG is split equally.
  */
class DefaultBoxSelector(override val reemissionDataOpt: Option[ReemissionData],
                         changeBySize: Boolean) extends BoxSelector {

  def this(reemissionDataOpt: Option[ReemissionData]) = this(reemissionDataOpt, changeBySize = false)

  import BoxSelector._
  import DefaultBoxSelector._

  // helper function which returns count of assets in `initialMap` not fully spent in `subtractor`
  private def diffCount(initialMap: mutable.Map[ModifierId, Long], subtractor: TokensMap): Int = {
    initialMap.foldLeft(0){case (cnt, (tokenId, tokenAmt)) =>
      if (tokenAmt - subtractor.getOrElse(tokenId, 0L) > 0) {
        cnt + 1
      } else {
        cnt
      }
    }
  }

  override def select[T <: ErgoBoxAssets](inputBoxes: Iterator[T],
                                          externalFilter: T => Boolean,
                                          targetBalance: Long,
                                          targetAssets: TokensMap): Either[BoxSelectionError, BoxSelectionResult[T]] = {
    //mutable structures to collect results
    val res = mutable.Buffer[T]()
    var currentBalance = 0L
    val currentAssets = mutable.Map[ModifierId, Long]()

    def pickUp(unspentBox: T) = {
      currentBalance = currentBalance + valueOf(unspentBox, reemissionDataOpt)
      AssetUtils.mergeAssetsMut(currentAssets, unspentBox.tokens)
      res += unspentBox
    }

    /**
      * Helper functions which checks whether enough ERGs collected
      */
    def balanceMet: Boolean = if (changeBySize) changeFunded else {
      val diff = currentBalance - targetBalance

      // We estimate how many ERG needed for assets in change boxes
      val assetsDiff = diffCount(currentAssets, targetAssets)
      val diffThreshold = if (assetsDiff <= 0) {
        0
      } else {
        MinBoxValue * (assetsDiff / MaxAssetsPerBox + 1)
      }

      diff >= diffThreshold
    }

    /**
      * Helper functions which checks whether enough ERGs collected for change boxes, by size of the boxes
      */
    def changeFunded: Boolean = {
      val diff = currentBalance - targetBalance
      diff >= 0 && {
        var assetsCount = 0
        var assetsSize = 0L
        currentAssets.foreach { case (id, amt) =>
          val left = amt - targetAssets.getOrElse(id, 0L)
          if (left > 0) {
            assetsCount += 1
            assetsSize += assetSize(left)
          }
        }
        (diff == 0 && assetsCount == 0) || diff >= minChangeValue(assetsSize, assetsCount / MinAssetsPerFullBox + 1)
      }
    }

    /**
      * Helper functions which checks whether enough assets collected
      */
    def assetsMet: Boolean = {
      targetAssets.forall {
        case (id, targetAmt) => currentAssets.getOrElse(id, 0L) >= targetAmt
      }
    }

    @tailrec
    def pickBoxes(boxesIterator: Iterator[T], filterFn: T => Boolean, successFn: => Boolean): Boolean =
      if (successFn) {
        true
      } else if (!boxesIterator.hasNext) {
        false
      } else {
        val box = boxesIterator.next()
        if (filterFn(box)) pickUp(box)
        pickBoxes(boxesIterator, filterFn, successFn)
      }

    //first, we pick all the boxes until ergo target balance is met
    //(if there are no more boxes, change by size is checked below, when it is formed)
    if (pickBoxes(inputBoxes, externalFilter, balanceMet) || (changeBySize && currentBalance >= targetBalance)) {
      //then we pick boxes until all the target asset amounts are met (we pick only boxes containing needed assets).
      //If this condition is satisfied on the previous step, we will do one extra call to pickBoxes
      //with no touching the iterator (which is not that much).
      if (pickBoxes(
        inputBoxes,
        bc =>
          externalFilter(bc) && bc.tokens.exists {
            case (id, _) =>
              val targetAmt = targetAssets.getOrElse(id, 0L)
              lazy val currentAmt = currentAssets.getOrElse(id, 0L)
              targetAmt > 0 && targetAmt > currentAmt
          },
        assetsMet
      )) {
        if (changeBySize) {
          // boxes picked for their assets may need more ERG for change
          pickBoxes(inputBoxes, externalFilter, balanceMet)
        }
        formChangeBoxes(currentBalance, targetBalance, currentAssets, targetAssets).mapRight { changeBoxes =>
          selectionResultWithEip27Output(res.toSeq, changeBoxes)
        }
      } else {
        Left(NotEnoughTokensError(
          s"not enough boxes to meet token needs $targetAssets (found only $currentAssets)", currentAssets.toMap)
        )
      }
    } else {
      Left(NotEnoughErgsError(
        s"not enough boxes to meet ERG needs $targetBalance (found only $currentBalance)", currentBalance)
      )
    }
  }

  /**
    * Helper method to construct change outputs
    *
    * @param foundBalance - ERG balance of boxes collected
    *                       (spendable only, so after possibly deducting re-emission tokens)
    * @param targetBalance - ERG amount to be transferred to recipients
    * @param foundBoxAssets - assets balances of boxes
    * @param targetBoxAssets - assets amounts to be transferred to recipients
    * @return
    */
  def formChangeBoxes(foundBalance: Long,
                      targetBalance: Long,
                      foundBoxAssets: mutable.Map[ModifierId, Long],
                      targetBoxAssets: TokensMap): Either[BoxSelectionError, Seq[ErgoBoxAssets]] = {
    AssetUtils.subtractAssetsMut(foundBoxAssets, targetBoxAssets)
    val changeBalance = foundBalance - targetBalance
    if (changeBySize && foundBoxAssets.nonEmpty) {
      formChangeBoxesBySize(changeBalance, foundBoxAssets)
    } else {
      formEqualChangeBoxes(changeBalance, foundBoxAssets)
    }
  }

  // every change box gets ERG needed for its size, and an equal share of ERG left
  private def formChangeBoxesBySize(changeBalance: Long,
                                    changeAssets: mutable.Map[ModifierId, Long]): Either[BoxSelectionError, Seq[ErgoBoxAssets]] = {
    val groups = groupBySize(changeAssets)
    val minValues = groups.map(assets => minChangeValue(assets.valuesIterator.map(assetSize).sum, 1))
    val surplus = changeBalance - minValues.sum
    if (surplus < 0) {
      Left(NotEnoughCoinsForChangeBoxesError(
        s"Not enough nanoERGs ($changeBalance nanoERG) to create ${groups.size} change boxes, \nfor $groups"
      ))
    } else {
      val share = surplus / groups.size
      val remainder = surplus % groups.size
      Right(groups.zip(minValues).zipWithIndex.map { case ((assets, minValue), idx) =>
        ErgoBoxAssetsHolder(minValue + share + (if (idx == 0) remainder else 0L), assets)
      })
    }
  }

  private def formEqualChangeBoxes(changeBalance: Long,
                                   changeAssets: mutable.Map[ModifierId, Long]): Either[BoxSelectionError, Seq[ErgoBoxAssets]] = {
    val changeBoxesAssets: Seq[mutable.Map[ModifierId, Long]] = changeAssets.grouped(MaxAssetsPerBox).toIndexedSeq
    //at least a minimum amount of ERG should be assigned per a created box
    if (changeBoxesAssets.size * MinBoxValue > changeBalance) {
      Left(NotEnoughCoinsForChangeBoxesError(
        s"Not enough nanoERGs ($changeBalance nanoERG) to create ${changeBoxesAssets.size} change boxes, \nfor $changeBoxesAssets"
      ))
    } else {
      val changeBoxes = if (changeBoxesAssets.nonEmpty) {
        val baseChangeBalance = changeBalance / changeBoxesAssets.size

        val changeBoxesNoBalanceAdjusted = changeBoxesAssets.map { a =>
          ErgoBoxAssetsHolder(baseChangeBalance, a.toMap)
        }

        val modifiedBoxOpt = changeBoxesNoBalanceAdjusted.headOption.map { firstBox =>
          ErgoBoxAssetsHolder(
            changeBalance - baseChangeBalance * (changeBoxesAssets.size - 1),
            firstBox.tokens
          )
        }

        modifiedBoxOpt.toSeq ++ changeBoxesNoBalanceAdjusted.tail
      } else if (changeBalance > 0) {
        Seq(ErgoBoxAssetsHolder(changeBalance))
      } else {
        Seq.empty
      }
      Right(changeBoxes)
    }
  }

}

object DefaultBoxSelector {

  // Size of a change box without assets: script (36 bytes for P2PK), counters (2), creation height (4),
  // transaction id (32), output index (1) and value. Value takes 3 bytes if it is close to the minimum needed for
  // any box, and 9 bytes at most.
  private val ChangeBoxSizeNoValue = 36 + 2 + 4 + 32 + 1
  private val MaxAssetsSizePerBox = MaxBoxSize.value.toInt - ChangeBoxSizeNoValue - 9

  // any 97 assets fit into a box, whatever their amounts are (32 bytes for id and up to 9 for amount per asset)
  private val MinAssetsPerFullBox = MaxAssetsSizePerBox / (32 + 9)

  private def vlqSize(value: Long): Int = (70 - java.lang.Long.numberOfLeadingZeros(value | 1)) / 7

  private def assetSize(amount: Long): Int = 32 + vlqSize(amount)

  // ERG needed for change boxes
  private def minChangeValue(assetsSize: Long, boxes: Int): Long =
    (assetsSize + boxes * (ChangeBoxSizeNoValue + 3)) * BoxSelector.MinValuePerByteDefault

  /** Whether a change box with P2PK script is not too big and has enough ERG for its size */
  private[boxes] def isValidChange(box: ErgoBoxAssets): Boolean = {
    val size = ChangeBoxSizeNoValue + vlqSize(box.value) + box.tokens.valuesIterator.map(assetSize).sum
    size <= MaxBoxSize.value && box.value >= size.toLong * BoxSelector.MinValuePerByteDefault
  }

  // split assets into groups, any group fits into one change box
  private def groupBySize(assets: mutable.Map[ModifierId, Long]): Seq[TokensMap] = {
    val groups = mutable.ArrayBuffer[mutable.Map[ModifierId, Long]]()
    var groupSize = 0
    assets.foreach { case asset@(_, amount) =>
      val size = assetSize(amount)
      if (groups.isEmpty || groups.last.size == MaxAssetsPerBox || groupSize + size > MaxAssetsSizePerBox) {
        groups += mutable.Map.empty
        groupSize = 0
      }
      groups.last += asset
      groupSize += size
    }
    groups.map(_.toMap)
  }

  final case class NotEnoughErgsError(message: String, balanceFound: Long) extends BoxSelectionError

  final case class NotEnoughTokensError(message: String, tokensFound: Map[ModifierId, Long]) extends BoxSelectionError

  final case class NotEnoughCoinsForChangeBoxesError(message: String) extends BoxSelectionError

}
