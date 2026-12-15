package a2.analysis

import a2.model.{Analysis, BucketResult, Row}
import AnalysisHelpers.minMaxOf

/** Q4: Distribution of `usdprice` values across 5 equal-width histogram buckets. */
object Q4Analysis extends Analysis[BucketResult]:

  private val BucketCount: Int = 5
  private val LastBucketIndex: Int = BucketCount - 1

  /** Section header label for Q4. */
  override val name: String = "Q4"

  /** Computes 5 equal-width buckets over accepted rows' `usdprice`.
   *
   * @param rows accepted dataset rows
   * @return five `(bucketIndex, lowerBound, upperBound, count)` tuples
   */
  override def run(rows: Seq[Row]): BucketResult =
    minMaxOf(rows)(_.usdprice) match
      case None =>
        BucketResult((0 until BucketCount).map(i => (i, 0.0, 0.0, 0)))
      case Some((minVal, maxVal)) =>
        val width: Double = (maxVal - minVal) / BucketCount.toDouble
        val bucketFor: Row => Int = row =>
          if maxVal == minVal then 0
          else
            val raw = math.floor((row.usdprice - minVal) / width).toInt
            math.max(0, math.min(raw, LastBucketIndex))
        val counts: Map[Int, Int] =
          rows.groupMapReduce(bucketFor)(_ => 1)(_ + _)
        val buckets: Seq[(Int, Double, Double, Int)] =
          (0 until BucketCount).map { i =>
            val lower = minVal + i.toDouble * width
            val upper = minVal + (i + 1).toDouble * width
            (i, lower, upper, counts.getOrElse(i, 0))
          }
        BucketResult(buckets)