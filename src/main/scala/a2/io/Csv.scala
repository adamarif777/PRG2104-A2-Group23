package a2.io

import scala.annotation.tailrec

/** One CSV record: its raw text (used for duplicate detection) and its parsed fields. */
final case class CsvRecord(text: String, fields: Vector[String])

/** An RFC 4180 reader that works on a lazy stream of physical lines.
  *
  * Quoted fields may contain commas, doubled quotes (`""`) and line breaks. A record whose
  * quotes are still open at the end of a line continues on the next line, so a record is
  * complete exactly when it holds an even number of `"` characters. Blank lines between
  * records are skipped; blank lines inside a quoted field are kept as part of the field.
  */
object Csv:
  private val Quote = '"'
  private val Separator = ','
  private val ByteOrderMark = "\uFEFF"

  /** Groups physical lines into records and parses each one. Lazy: reads one line at a time. */
  def records(lines: Iterator[String]): Iterator[CsvRecord] =
    recordTexts(lines).map(text => CsvRecord(text, parseFields(text)))

  /** Joins physical lines into the raw text of each logical record, skipping blank lines. */
  def recordTexts(lines: Iterator[String]): Iterator[String] =
    val withEnd = lines.zipWithIndex.map((line, i) => Some(if i == 0 then stripBom(line) else line)) ++
      Iterator.single(None)
    withEnd
      .scanLeft(Joiner.Empty)((joiner, next) => next.fold(joiner.finish)(joiner.add))
      .flatMap(_.emitted)

  /** Splits one record's text into fields, removing quotes and un-doubling `""`. */
  def parseFields(text: String): Vector[String] =
    @tailrec
    def loop(position: Int, fields: Vector[String]): Vector[String] =
      val (field, end) = readField(text, position)
      val collected = fields :+ field
      if end >= text.length then collected else loop(end + 1, collected)
    loop(0, Vector.empty)

  /** Reads the field starting at `start`; returns it and the index of the separator after it. */
  private def readField(text: String, start: Int): (String, Int) =
    if start < text.length && text.charAt(start) == Quote then
      val close = closingQuote(text, start + 1)
      val inner = text.substring(start + 1, close).replace("\"\"", "\"")
      // Characters after the closing quote (malformed input) are kept, as most CSV readers do.
      val end = nextSeparator(text, (close + 1).min(text.length))
      (inner + text.substring((close + 1).min(end), end), end)
    else
      val end = nextSeparator(text, start)
      (text.substring(start, end), end)

  /** Index of the quote that closes a quoted field opened just before `from`, or the text length. */
  @tailrec
  private def closingQuote(text: String, from: Int): Int =
    val next = text.indexOf(Quote, from)
    if next < 0 then text.length
    else if next + 1 < text.length && text.charAt(next + 1) == Quote then closingQuote(text, next + 2)
    else next

  private def nextSeparator(text: String, from: Int): Int =
    val next = text.indexOf(Separator, from)
    if next < 0 then text.length else next

  private def stripBom(line: String): String = line.stripPrefix(ByteOrderMark)

  private def quoteCount(line: String): Int = line.count(_ == Quote)

  /** Immutable state of the line-joining scan.
    *
    * @param pending text of a record whose quotes are still open, with its quote count
    * @param emitted the record completed by the last step, if any
    */
  private final case class Joiner(pending: Option[(String, Int)], emitted: Option[String]):
    def add(line: String): Joiner = pending match
      case None if line.trim.isEmpty => Joiner.Empty
      case None                      => Joiner.close(line, quoteCount(line))
      case Some((text, quotes))      => Joiner.close(text + "\n" + line, quotes + quoteCount(line))

    /** End of input: an unterminated quoted record is still emitted, as one (malformed) record. */
    def finish: Joiner = Joiner(None, pending.map(_._1))

  private object Joiner:
    val Empty: Joiner = Joiner(None, None)

    def close(text: String, quotes: Int): Joiner =
      if quotes % 2 == 0 then Joiner(None, Some(text)) else Joiner(Some((text, quotes)), None)
