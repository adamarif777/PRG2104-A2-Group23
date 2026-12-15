package a2.model

/** Common result ADT returned by Q1–Q4 analyses before report formatting. */
sealed trait AnalysisResult

/** Ranked Top-N results: `(rank, name, value)`. */
final case class TopNResult(items: Seq[(Int, String, Double)]) extends AnalysisResult

/** Grouped share results: `(groupKey, percentageShare)`. */
final case class GroupShareResult(items: Seq[(String, Double)]) extends AnalysisResult

/** Filtered Top-P% results: `(name, attr1Mean, attr2Mean)`. */
final case class FilteredTopResult(items: Seq[(String, Double, Double)]) extends AnalysisResult

/** Equal-width histogram buckets: `(bucketIndex, lower, upper, count)`. */
final case class BucketResult(buckets: Seq[(Int, Double, Double, Int)]) extends AnalysisResult

/** Polymorphic blueprint implemented by each analytical question.
 *
 * @tparam R result subtype produced by this analysis
 */
trait Analysis[+R]:
  /** Section header name (e.g. `"Q1"`). */
  def name: String

  /** Executes this analysis on accepted dataset rows. */
  def run(rows: Seq[Row]): R
