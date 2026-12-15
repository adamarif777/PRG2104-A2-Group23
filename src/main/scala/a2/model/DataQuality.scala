package a2.model

/** Running record counts for the data-quality report.
  *
  * @param read       records after the header (blank lines are not records)
  * @param rejectedBy rejected records per rejection category
  */
final case class DataQuality(read: Int, rejectedBy: Map[RejectKind, Int]):
  /** Records rejected for any reason. */
  def rejected: Int = rejectedBy.values.sum

  /** Records accepted; always `read - rejected`. */
  def accepted: Int = read - rejected

  /** Rejected records in one category (0 when none). */
  def countOf(kind: RejectKind): Int = rejectedBy.getOrElse(kind, 0)

  /** The counts after one more accepted record. */
  def withAccepted: DataQuality = copy(read = read + 1)

  /** The counts after one more record rejected for `kind`. */
  def withRejected(kind: RejectKind): DataQuality =
    DataQuality(read + 1, rejectedBy.updated(kind, countOf(kind) + 1))

object DataQuality:
  /** No records seen yet. */
  val Empty: DataQuality = DataQuality(0, Map.empty)
