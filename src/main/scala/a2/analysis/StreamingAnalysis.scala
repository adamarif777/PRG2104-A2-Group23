package a2.analysis

import a2.model.{GroupShareResult, Row, TopNResult}
import AnalysisHelpers.{round2, safeDiv, topN}

/** Immutable accumulator holding Q1 and Q2 state during a single streaming pass.
 *
 * @param q1Stats  per-commodity `(usdSum, count)` for Q1
 * @param q2Sums   per-category `usdSum` for Q2
 * @param totalUsd grand total `usdprice` across all streamed rows
 */
final case class StreamAcc(
                            q1Stats: Map[String, (Double, Int)],
                            q2Sums: Map[String, Double],
                            totalUsd: Double
                          )

/** Companion object providing the initial empty streaming accumulator. */
object StreamAcc:
  /** Empty initial accumulator for `foldLeft`. */
  val empty: StreamAcc = StreamAcc(Map.empty, Map.empty, 0.0)

/** Distinction D3: Computes Q1 and Q2 together in one pass over an `Iterator[Row]`. */
object StreamingAnalysis:

  private val TopSize: Int = 6
  private val PercentScale: Double = 100.0

  /** Folds a single incoming row into the immutable streaming accumulator.
   *
   * @param acc current accumulator state
   * @param row next row from the iterator
   * @return updated accumulator state
   */
  def step(acc: StreamAcc, row: Row): StreamAcc =
    val (prevSum, prevCount) = acc.q1Stats.getOrElse(row.commodity, (0.0, 0))
    val nextQ1 = acc.q1Stats.updated(row.commodity, (prevSum + row.usdprice, prevCount + 1))
    val prevCatSum = acc.q2Sums.getOrElse(row.category, 0.0)
    val nextQ2 = acc.q2Sums.updated(row.category, prevCatSum + row.usdprice)
    StreamAcc(nextQ1, nextQ2, acc.totalUsd + row.usdprice)

  /** Computes Q1 and Q2 in a single pass without materializing rows as a `List`.
   *
   * @param rows single-use iterator of accepted rows
   * @return tuple of `(TopNResult, GroupShareResult)` matching Q1 and Q2
   */
  def runSinglePass(rows: Iterator[Row]): (TopNResult, GroupShareResult) =
    val finalAcc = rows.foldLeft(StreamAcc.empty)(step)
    val q1Averages = finalAcc.q1Stats.toSeq.map { case (commodity, (sum, count)) =>
      (commodity, safeDiv(sum, count.toDouble))
    }
    val q1Top = topN(q1Averages, TopSize) { case (commodity, value) => (-round2(value), commodity) }
    val q1Ranked = q1Top.zipWithIndex.map { case ((commodity, value), idx) =>
      (idx + 1, commodity, value)
    }
    val q2Shares = finalAcc.q2Sums.toSeq
      .map { case (category, catSum) =>
        (category, safeDiv(catSum, finalAcc.totalUsd) * PercentScale)
      }
      .sortBy(_._1)
    (TopNResult(q1Ranked), GroupShareResult(q2Shares))