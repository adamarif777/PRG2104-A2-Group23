package a2.analysis

import a2.model.{Analysis, FilteredTopResult, Row}
import AnalysisHelpers.{meanOf, round2, safeDiv, topN}

/** Q3: Top 35% of markets by mean USD price whose mean local price exceeds the overall market mean. */
object Q3Analysis extends Analysis[FilteredTopResult]:

  private val PercentileCut: Double = 35.0
  private val PercentDivisor: Double = 100.0

  /** Section header label for Q3. */
  override val name: String = "Q3"

  /** Computes filtered Top-35% markets by `usdprice` mean where `price` mean exceeds overall mean.
   *
   * @param rows accepted dataset rows
   * @return ordered `(market, meanUsdPrice, meanLocalPrice)` tuples
   */
  override def run(rows: Seq[Row]): FilteredTopResult =
    val grouped: Map[String, (Double, Double, Int)] =
      rows.groupMapReduce(_.market)(r => (r.usdprice, r.price, 1)) {
        case ((u1, l1, c1), (u2, l2, c2)) => (u1 + u2, l1 + l2, c1 + c2)
      }
    val entityStats: Seq[(String, Double, Double)] =
      grouped.toSeq.map { case (market, (usdSum, localSum, count)) =>
        (market, safeDiv(usdSum, count.toDouble), safeDiv(localSum, count.toDouble))
      }
    val overallLocalMean: Double = meanOf(entityStats)(_._3)
    val topCount: Int = math.ceil(PercentileCut / PercentDivisor * entityStats.size).toInt
    val topMarkets: Seq[(String, Double, Double)] =
      topN(entityStats, topCount) { case (market, usdMean, _) => (-round2(usdMean), market) }
    val filtered: Seq[(String, Double, Double)] =
      topMarkets.filter { case (_, _, localMean) => localMean > overallLocalMean }
    FilteredTopResult(filtered)
