package a2.report

import a2.model.{DataQuality, RejectKind}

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
