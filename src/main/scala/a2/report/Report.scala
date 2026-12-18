package a2.report

import a2.model.{AnalysisResult, BucketResult, DataQuality, FilteredTopResult, GroupShareResult, RejectKind, TopNResult}
import java.util.Locale

/** Turns results into the lines of the output. Only this layer decides the text format. */
object Report:
  /** The `== DATA QUALITY ==` section: read, accepted, rejected, then one line per reason. */
  def dataQuality(quality: DataQuality): List[String] =
    List(
      "== DATA QUALITY ==",
      s"read|${quality.read}",
      s"accepted|${quality.accepted}",
      s"rejected|${quality.rejected}",
      s"wrong_column_count|${quality.countOf(RejectKind.WrongColumnCount)}",
      s"missing_field|${quality.countOf(RejectKind.MissingField)}",
      s"bad_number|${quality.countOf(RejectKind.BadNumber)}",
      s"duplicate|${quality.countOf(RejectKind.Duplicate)}"
    )

  /** Formats one `== Qn ==` section from an [[AnalysisResult]]. */
  // ai-assisted: #4 (D)
  def section(title: String, result: AnalysisResult): List[String] =
    val header = s"== $title =="
    val body = result match
      case TopNResult(items) =>
        items.map { case (rank, name, value) => s"$rank|$name|${fmt(value)}" }.toList
      case GroupShareResult(items) =>
        items.map { case (key, value) => s"$key|${fmt(value)}" }.toList
      case FilteredTopResult(items) =>
        items.map { case (name, a1, a2) => s"$name|${fmt(a1)}|${fmt(a2)}" }.toList
      case BucketResult(buckets) =>
        buckets.map { case (idx, lower, upper, count) => s"$idx|${fmt(lower)}|${fmt(upper)}|$count" }.toList
    header :: body

  private def fmt(value: Double): String =
    "%.2f".formatLocal(Locale.US, value)
