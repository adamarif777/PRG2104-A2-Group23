package a2.analysis

import scala.math.BigDecimal.RoundingMode

/** Shared pure, generic helpers reused across multiple analyses. */
object AnalysisHelpers:

  /** Rounds a number to 2 decimal places using half-up rounding for tie-breaking.
   *
   * @param value input double value
   * @return rounded BigDecimal at scale 2
   */
  def round2(value: Double): BigDecimal =
    BigDecimal.valueOf(value).setScale(2, RoundingMode.HALF_UP)

  /** Safely divides two numbers, returning `0.0` when the denominator is zero.
   *
   * @param numerator   dividend
   * @param denominator divisor
   * @return quotient or `0.0`
   */
  def safeDiv(numerator: Double, denominator: Double): Double =
    if denominator == 0.0 then 0.0 else numerator / denominator

  /** Returns the first `n` elements ordered by a sortable key.
   *
   * @param xs  input collection
   * @param n   maximum number of items to keep
   * @param key projection from element to sortable key
   * @tparam A element type
   * @tparam K key type with an Ordering
   * @return top `n` elements
   */
  def topN[A, K: Ordering](xs: Seq[A], n: Int)(key: A => K): Seq[A] =
    xs.sortBy(key).take(math.max(0, n))

  /** Computes the arithmetic mean of a sequence in a single pass.
   *
   * @param xs      input collection
   * @param extract numeric value extractor
   * @tparam A element type
   * @return arithmetic mean, or `0.0` if `xs` is empty
   */
  def meanOf[A](xs: Seq[A])(extract: A => Double): Double =
    val (sum, count) = xs.foldLeft((0.0, 0)) { case ((accSum, accCount), item) =>
      (accSum + extract(item), accCount + 1)
    }
    safeDiv(sum, count.toDouble)

  /** Sums a numeric field per group key in a single pass.
   *
   * @param xs    input collection
   * @param key   grouping key extractor
   * @param value numeric value extractor
   * @tparam A element type
   * @tparam K group key type
   * @return map of group key to total sum
   */
  def groupSum[A, K](xs: Seq[A])(key: A => K)(value: A => Double): Map[K, Double] =
    xs.groupMapReduce(key)(value)(_ + _)

  /** Finds the minimum and maximum extracted values in a single pass.
   *
   * @param xs      input collection
   * @param extract numeric value extractor
   * @tparam A element type
   * @return `Some((min, max))`, or `None` if `xs` is empty
   */
  def minMaxOf[A](xs: Seq[A])(extract: A => Double): Option[(Double, Double)] =
    xs match
      case Nil => None
      case head +: tail =>
        val first = extract(head)
        Some(tail.foldLeft((first, first)) { case ((curMin, curMax), item) =>
          val v = extract(item)
          (math.min(curMin, v), math.max(curMax, v))
        })
