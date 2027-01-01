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
  * @param changeBySizeOpt   - if provided, assets and ERG are split between change boxes by size of the boxes. Otherwise,
  *                            there are up to `MaxAssetsPerBox` assets in a box and ERG is split equally.
  */
class DefaultBoxSelector(override val reemissionDataOpt: Option[ReemissionData],
                         changeBySizeOpt: Option[DefaultBoxSelector.ChangeBySize]) extends BoxSelector {

  def this(reemissionDataOpt: Option[ReemissionData]) = this(reemissionDataOpt, changeBySizeOpt = None)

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
    def balanceMet: Boolean = changeBySizeOpt.map(changeFunded).getOrElse {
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
      * Helper functions which checks whether enough ERGs collected for change boxes and for payment to re-emission
      * contract, by size of the boxes
      */
    def changeFunded(changeBySize: ChangeBySize): Boolean = {
      val diff = currentBalance - targetBalance
      diff >= 0 && {
        val changeAssets = withoutReemissionTokens(currentAssets.toSeq.collect {
          case (id, amt) if amt > targetAssets.getOrElse(id, 0L) => id -> (amt - targetAssets.getOrElse(id, 0L))
        })
        val toReemission = reemissionTokens(currentAssets)
        changeBySize.maybeEnough(diff, changeAssets) &&
          changeBySize.changeBoxes(diff, changeAssets, toReemission).exists(changeBySize.isValid(_, toReemission))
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

    // boxes without needed assets which are seen during search for the assets
    val skipped = mutable.Buffer[T]()

    //first, we pick all the boxes until ergo target balance is met
    //(if there are no more boxes, change by size is checked below, when it is formed)
    if (pickBoxes(inputBoxes, externalFilter, balanceMet) || (changeBySizeOpt.isDefined && currentBalance >= targetBalance)) {
      //then we pick boxes until all the target asset amounts are met (we pick only boxes containing needed assets).
      //If this condition is satisfied on the previous step, we will do one extra call to pickBoxes
      //with no touching the iterator (which is not that much).
      if (pickBoxes(
        inputBoxes,
        bc =>
          externalFilter(bc) && {
            val needed = bc.tokens.exists {
              case (id, _) =>
                val targetAmt = targetAssets.getOrElse(id, 0L)
                lazy val currentAmt = currentAssets.getOrElse(id, 0L)
                targetAmt > 0 && targetAmt > currentAmt
            }
            if (!needed) skipped += bc
            needed
          },
        assetsMet
      )) {
        if (changeBySizeOpt.isDefined) {
          // boxes picked for their assets may need more ERG for change
          pickBoxes(skipped.iterator ++ inputBoxes, externalFilter, balanceMet)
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
    val toReemission = reemissionTokens(foundBoxAssets)
    AssetUtils.subtractAssetsMut(foundBoxAssets, targetBoxAssets)
    val changeBalance = foundBalance - targetBalance
    changeBySizeOpt match {
      case Some(changeBySize) =>
        changeBySize.changeBoxes(changeBalance, withoutReemissionTokens(foundBoxAssets.toSeq), toReemission).toRight(
          NotEnoughCoinsForChangeBoxesError(s"Not enough nanoERGs ($changeBalance nanoERG) to create change boxes for $foundBoxAssets")
        )
      case None =>
        formEqualChangeBoxes(changeBalance, foundBoxAssets)
    }
  }

  private def reemissionTokens(assets: mutable.Map[ModifierId, Long]): Long =
    reemissionDataOpt.flatMap(data => assets.get(data.reemissionTokenId)).getOrElse(0L)

  // re-emission tokens are exchanged for ERG paid to re-emission contract, so they are not in change
  private def withoutReemissionTokens(assets: Seq[(ModifierId, Long)]): Seq[(ModifierId, Long)] =
    assets.filterNot { case (id, _) => reemissionDataOpt.exists(_.reemissionTokenId == id) }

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

  // size of P2PK script
  private val P2PKSize = 36

  // size of a number in VLQ encoding
  private def vlqSize(value: Long): Int = (70 - java.lang.Long.numberOfLeadingZeros(value | 1)) / 7

  private def assetSize(amount: Long): Int = 32 + vlqSize(amount)

  /**
    * Split of change by size of change boxes. Sizes are calculated for P2PK change script.
    *
    * @param minValuePerByte           - current minimum value of a box, in nanoERG per byte
    * @param height                    - creation height of change boxes
    * @param paymentsCount             - number of transaction outputs before change boxes, without a payment to
    *                                    re-emission contract, which is between them if re-emission tokens are spent
    * @param payToReemissionScriptSize - size of pay-to-reemission script, in bytes
    */
  final case class ChangeBySize(minValuePerByte: Int, height: Int, paymentsCount: Int, payToReemissionScriptSize: Int) {

    // script, counters of assets and registers (2), creation height, transaction id (32), output index and assets
    private def sizeNoValue(scriptSize: Int, index: Int, assets: Iterable[(ModifierId, Long)]): Int =
      scriptSize + 2 + vlqSize(height) + 32 + vlqSize(index) + assets.iterator.map(asset => assetSize(asset._2)).sum

    private def firstChangeIndex(toReemission: Long): Int = paymentsCount + (if (toReemission > 0) 1 else 0)

    /** ERG needed for a change box with the assets */
    private[boxes] def minValue(assets: Iterable[(ModifierId, Long)], index: Int): Long = {
      def valueFor(valueSize: Int): Long = (sizeNoValue(P2PKSize, index, assets) + valueSize).toLong * minValuePerByte
      valueFor((1 to 9).find(size => vlqSize(valueFor(size)) <= size).getOrElse(9))
    }

    /** Quick check to do before `changeBoxes`, false if ERG is not enough even for the assets on their own */
    private[boxes] def maybeEnough(changeBalance: Long, assets: Seq[(ModifierId, Long)]): Boolean =
      changeBalance >= assets.iterator.map(asset => assetSize(asset._2).toLong).sum * minValuePerByte

    /**
      * Change boxes, where every box with assets gets ERG needed for its size. ERG left is divided equally, or goes
      * to one of the boxes if an equal share is not enough for one more byte of box value
      *
      * @param toReemission - amount to be paid to re-emission contract
      * @return None if there is not enough ERG
      */
    private[boxes] def changeBoxes(changeBalance: Long,
                                   assets: Seq[(ModifierId, Long)],
                                   toReemission: Long): Option[Seq[ErgoBoxAssets]] = {
      if (changeBalance < 0) {
        None
      } else if (assets.isEmpty) {
        Some(if (changeBalance > 0) Seq(ErgoBoxAssetsHolder(changeBalance)) else Seq.empty)
      } else {
        val firstIndex = firstChangeIndex(toReemission)
        val groups = group(assets, firstIndex, vlqSize(changeBalance))
        val minValues = groups.zipWithIndex.map { case (g, i) => minValue(g, firstIndex + i) }
        val surplus = changeBalance - minValues.sum
        if (surplus < 0) {
          None
        } else {
          val share = surplus / groups.size
          def split(shareOf: Int => Long): Seq[ErgoBoxAssets] = groups.indices.map { i =>
            ErgoBoxAssetsHolder(minValues(i) + shareOf(i), groups(i))
          }
          val equalShares = split(i => if (i == 0) share + surplus % groups.size else share)
          // a share may be not enough for one more byte of box value, then one of the boxes gets all the ERG left
          (Iterator(equalShares) ++ groups.indices.iterator.map(one => split(i => if (i == one) surplus else 0L)))
            .find(areValid(_, firstIndex))
            .orElse(Some(equalShares))
        }
      }
    }

    private def isEnough(value: Long, sizeNoValue: Int): Boolean = {
      val size = sizeNoValue + vlqSize(value)
      size <= MaxBoxSize.value && value >= size.toLong * minValuePerByte
    }

    private def areValid(changeBoxes: Seq[ErgoBoxAssets], firstIndex: Int): Boolean =
      changeBoxes.zipWithIndex.forall { case (box, i) =>
        isEnough(box.value, sizeNoValue(P2PKSize, firstIndex + i, box.tokens))
      }

    /** Whether change boxes and a payment to re-emission contract are not too big and have enough ERG for their size */
    private[boxes] def isValid(changeBoxes: Seq[ErgoBoxAssets], toReemission: Long): Boolean =
      (toReemission == 0 || isEnough(toReemission, sizeNoValue(payToReemissionScriptSize, paymentsCount, Seq.empty))) &&
        areValid(changeBoxes, firstChangeIndex(toReemission))

    // split assets into groups, any group fits into one change box
    private def group(assets: Seq[(ModifierId, Long)], firstIndex: Int, maxValueSize: Int): Seq[TokensMap] = {
      val groups = mutable.ArrayBuffer[mutable.Map[ModifierId, Long]]()
      var spaceLeft = 0
      assets.foreach { case asset@(_, amount) =>
        val size = assetSize(amount)
        if (groups.isEmpty || groups.last.size == MaxAssetsPerBox || size > spaceLeft) {
          spaceLeft = MaxBoxSize.value.toInt - sizeNoValue(P2PKSize, firstIndex + groups.size, Seq.empty) - maxValueSize
          groups += mutable.Map.empty
        }
        groups.last += asset
        spaceLeft -= size
      }
      groups.map(_.toMap).toSeq
    }
  }

  final case class NotEnoughErgsError(message: String, balanceFound: Long) extends BoxSelectionError

  final case class NotEnoughTokensError(message: String, tokensFound: Map[ModifierId, Long]) extends BoxSelectionError

  final case class NotEnoughCoinsForChangeBoxesError(message: String) extends BoxSelectionError

}
