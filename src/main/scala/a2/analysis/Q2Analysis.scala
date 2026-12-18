package a2.analysis

import a2.model.{Analysis, GroupShareResult, Row}
import AnalysisHelpers.{groupSum, safeDiv}

//Q2: Percentage share of grand total USD price per food category, sorted by category name.
object Q2Analysis extends Analysis[GroupShareResult]:

  private val PercentScale: Double = 100.0

  override val name: String = "Q2"

  //Computes each category's percentage share of total `usdprice`.
  override def run(rows: Seq[Row]): GroupShareResult =
    // ai-assisted: #3 (E)
    val (byCategory, grandTotal) =
      rows.foldLeft((Map.empty[String, Double], 0.0)) { case ((accMap, accTotal), r) =>
        val prev = accMap.getOrElse(r.category, 0.0)
        (accMap.updated(r.category, prev + r.usdprice), accTotal + r.usdprice)
      }
    val shares: Seq[(String, Double)] =
      byCategory.toSeq
        .map { case (category, categorySum) =>
          (category, safeDiv(categorySum, grandTotal) * PercentScale)
        }
        .sortBy(_._1)
    GroupShareResult(shares)
