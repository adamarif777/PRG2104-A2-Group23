package a2.analysis

import a2.model.{Analysis, Row, TopNResult}
import AnalysisHelpers.{round2, safeDiv, topN}

/** Q1: Top 6 commodities ranked by mean USD price (ties at 2 dp ordered by name ascending). */
object Q1Analysis extends Analysis[TopNResult]:

  private val TopSize: Int = 6

  /** Section header label for Q1. */
  override val name: String = "Q1"

  /** Computes the Top-6 commodities by mean `usdprice`.
   *
   * @param rows accepted dataset rows
   * @return ranked `(rank, commodity, meanUsdPrice)` items
   */
  override def run(rows: Seq[Row]): TopNResult =
    val stats: Map[String, (Double, Int)] =
      rows.groupMapReduce(_.commodity)(r => (r.usdprice, 1)) {
        case ((s1, c1), (s2, c2)) => (s1 + s2, c1 + c2)
      }
    val averages: Seq[(String, Double)] =
      stats.toSeq.map { case (commodity, (sum, count)) =>
        (commodity, safeDiv(sum, count.toDouble))
      }
    val top: Seq[(String, Double)] =
      topN(averages, TopSize) { case (commodity, value) => (-round2(value), commodity) }
    val ranked: Seq[(Int, String, Double)] =
      top.zipWithIndex.map { case ((commodity, value), idx) => (idx + 1, commodity, value) }
    TopNResult(ranked)
