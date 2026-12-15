package a2.model

/** Why one CSV record was rejected. Every rejected record yields exactly one value. */
sealed trait ParseError:
  /** 1-based number of the record after the header. */
  def record: Int

  /** The rejection category this error is counted under in the data-quality report. */


cat > src/main/scala/a2/model/ParseError.scala <<'EOF'
package a2.model

/** Why one CSV record was rejected. Every rejected record yields exactly one value. */
sealed trait ParseError:
  /** 1-based number of the record after the header. */
  def record: Int

  /** The rejection category this error is counted under in the data-quality report. */
  def kind: RejectKind

/** The four rejection categories of the brief, in the order the loader checks them. */
enum RejectKind:
  /** Field count differs from the header. */
  case WrongColumnCount

  /** A required column is empty. */
  case MissingField

  /** A numeric column does not parse to a finite number. */
  case BadNumber

  /** Same text as an earlier accepted record. */
  case Duplicate

object ParseError:
  /** The record has a different number of fields from the header. */
  final case class WrongColumnCount(record: Int, expected: Int, found: Int) extends ParseError:
    val kind: RejectKind = RejectKind.WrongColumnCount

  /** A column named in submission.json is empty after trimming. */
  final case class MissingField(record: Int, column: String) extends ParseError:
    val kind: RejectKind = RejectKind.MissingField

  /** A numeric column does not parse, or parses to NaN or an infinity. */
  final case class BadNumber(record: Int, column: String, raw: String) extends ParseError:
    val kind: RejectKind = RejectKind.BadNumber

  /** The record text is identical to an earlier accepted record. */
  final case class Duplicate(record: Int) extends ParseError:
    val kind: RejectKind = RejectKind.Duplicate

/** A failure that stops the whole file from loading (as opposed to one bad record). */
sealed trait LoadError:
  /** A one-line description for standard error. */
  def message: String

object LoadError:
  /** The file could not be opened or read. */
  final case class Unreadable(path: String, reason: String) extends LoadError:
    def message: String = s"cannot read $path: $reason"

  /** The file has no header record. */
  final case class EmptyFile(path: String) extends LoadError:
    def message: String = s"$path has no header row"

  /** The header lacks a column the analyses need. */
  final case class MissingColumn(path: String, column: String) extends LoadError:
    def message: String = s"$path has no column named '$column'"
