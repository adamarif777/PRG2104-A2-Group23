package a2.io

import a2.model.{DataQuality, LoadError, ParseError, Row}

import java.nio.charset.CodingErrorAction
import scala.io.{Codec, Source}
import scala.util.Using

/** A loaded file: the data-quality counts and every accepted row, in file order. */
final case class Loaded(quality: DataQuality, rows: Vector[Row])

/** Reads a CSV file, checking each record as it goes past. */
object Loader:
  /** The file read when the program is given no argument. */
  val DefaultPath: String = "data/dataset.csv"

  /** UTF-8 on every platform; undecodable bytes become U+FFFD instead of failing. */
  private def utf8: Codec =
    Codec.UTF8
      .onMalformedInput(CodingErrorAction.REPLACE)
      .onUnmappableCharacter(CodingErrorAction.REPLACE)

  /** Loads the file. Never throws: every problem comes back as a `LoadError` or a count. */
  def load(path: String): Either[LoadError, Loaded] =
    Using(Source.fromFile(path)(using utf8))(source => loadLines(path, source.getLines())).toEither.left
      .map(e => LoadError.Unreadable(path, Option(e.getMessage).getOrElse(e.getClass.getSimpleName)))
      .flatten

  /** The same work on lines already in hand; used by `load` and by tests. */
  def loadLines(path: String, lines: Iterator[String]): Either[LoadError, Loaded] =
    val records = Csv.records(lines)
    if !records.hasNext then Left(LoadError.EmptyFile(path))
    else
      RowDecoder.fromHeader(path, records.next().fields).map { decoder =>
        val end = records.zipWithIndex.foldLeft(Scan.Start) { case (scan, (record, i)) =>
          val number = i + 1
          decoder
            .decode(number, record)
            .filterOrElse(_ => !scan.seen(record.text), ParseError.Duplicate(number)) match
            case Left(error) => scan.copy(quality = scan.quality.withRejected(error.kind))
            case Right(row)  => Scan(scan.quality.withAccepted, scan.seen + record.text, scan.rows :+ row)
        }
        Loaded(end.quality, end.rows)
      }

  /** Immutable state of one pass: counts, text of accepted records, accepted rows. */
  private final case class Scan(quality: DataQuality, seen: Set[String], rows: Vector[Row])

  private object Scan:
    val Start: Scan = Scan(DataQuality.Empty, Set.empty, Vector.empty)
