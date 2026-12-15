package a2

import a2.analysis.{Q1Analysis, Q2Analysis, StreamingAnalysis}
import a2.model.{GroupShareResult, Row, TopNResult}
import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

/** Benchmark runner for Distinction D3 comparing single-pass `Iterator` streaming vs `List` loading. */
object StreamingBenchmark:

  private val DefaultPath: String = "data/dataset.csv"
  private val NanosPerMilli: Double = 1_000_000.0

  private final case class ColIdx(
                                   date: Int,
                                   market: Int,
                                   category: Int,
                                   commodity: Int,
                                   price: Int,
                                   usdprice: Int
                                 )

  /** Runs both the streaming `Iterator` version and the `List` version on a CSV file.
   *
   * @param args optional first element specifying the CSV path (defaults to `data/dataset.csv`)
   */
  def main(args: Array[String]): Unit =
    val path = args.headOption.getOrElse(DefaultPath)

    val streamStart = System.nanoTime()
    val streamOut = runStreaming(path)
    val streamMs = (System.nanoTime() - streamStart) / NanosPerMilli

    val listStart = System.nanoTime()
    val listOut = runList(path)
    val listMs = (System.nanoTime() - listStart) / NanosPerMilli

    (streamOut, listOut) match
      case (Right(sRes), Right(lRes)) =>
        println(f"Streaming (Iterator) time: $streamMs%.2f ms")
        println(f"Materialized (List) time:  $listMs%.2f ms")
        println(s"Results identical:         ${sRes == lRes}")
        println(s"Q1 top item:               ${sRes._1.items.headOption}")
        println(s"Q2 categories count:       ${sRes._2.items.size}")
      case (Left(err), _) =>
        System.err.println(s"Streaming error: $err")
      case (_, Left(err)) =>
        System.err.println(s"List error: $err")

  /** Streams accepted rows through `StreamingAnalysis.runSinglePass` without collecting a `List`. */
  def runStreaming(path: String): Either[String, (TopNResult, GroupShareResult)] =
    Using(Source.fromFile(path, "UTF-8")) { source =>
      val lines = source.getLines()
      lines.nextOption() match
        case None => Left("Empty CSV file")
        case Some(headerLine) =>
          val header = splitFields(headerLine.toList, inQuotes = false, Nil, Nil)
          resolveIndices(header).map { idx =>
            val rows: Iterator[Row] =
              lines.flatMap(line => parseRow(line, idx, header.size))
            StreamingAnalysis.runSinglePass(rows)
          }
    }.toEither.left.map(_.getMessage).flatMap(identity)

  /** Loads all accepted rows into a `List[Row]` before running `Q1Analysis` and `Q2Analysis`. */
  def runList(path: String): Either[String, (TopNResult, GroupShareResult)] =
    Using(Source.fromFile(path, "UTF-8")) { source =>
      val lines = source.getLines()
      lines.nextOption() match
        case None => Left("Empty CSV file")
        case Some(headerLine) =>
          val header = splitFields(headerLine.toList, inQuotes = false, Nil, Nil)
          resolveIndices(header).map { idx =>
            val rows: List[Row] =
              lines.flatMap(line => parseRow(line, idx, header.size)).toList
            (Q1Analysis.run(rows), Q2Analysis.run(rows))
          }
    }.toEither.left.map(_.getMessage).flatMap(identity)

  private def resolveIndices(header: Vector[String]): Either[String, ColIdx] =
    val m = header.map(_.trim).zipWithIndex.toMap
    (for
      d <- m.get("date")
      mk <- m.get("market")
      cat <- m.get("category")
      com <- m.get("commodity")
      p <- m.get("price")
      u <- m.get("usdprice")
    yield ColIdx(d, mk, cat, com, p, u)).toRight("Header missing required columns")

  private def parseRow(line: String, idx: ColIdx, expectedLen: Int): Option[Row] =
    if line.trim.isEmpty then None
    else
      val fields = splitFields(line.toList, inQuotes = false, Nil, Nil)
      if fields.size != expectedLen then None
      else
        for
          date <- nonEmpty(fields(idx.date))
          market <- nonEmpty(fields(idx.market))
          category <- nonEmpty(fields(idx.category))
          commodity <- nonEmpty(fields(idx.commodity))
          price <- fields(idx.price).trim.toDoubleOption.filter(java.lang.Double.isFinite)
          usdprice <- fields(idx.usdprice).trim.toDoubleOption.filter(java.lang.Double.isFinite)
        yield Row(date, market, category, commodity, price, usdprice)

  private def nonEmpty(raw: String): Option[String] =
    val trimmed = raw.trim
    if trimmed.isEmpty then None else Some(trimmed)

  @tailrec
  private def splitFields(
                           chars: List[Char],
                           inQuotes: Boolean,
                           current: List[Char],
                           acc: List[String]
                         ): Vector[String] =
    chars match
      case Nil =>
        (current.reverse.mkString :: acc).reverse.toVector
      case '"' :: '"' :: rest if inQuotes =>
        splitFields(rest, inQuotes = true, '"' :: current, acc)
      case '"' :: rest =>
        splitFields(rest, !inQuotes, current, acc)
      case ',' :: rest if !inQuotes =>
        splitFields(rest, inQuotes = false, Nil, current.reverse.mkString :: acc)
      case ch :: rest =>
        splitFields(rest, inQuotes, ch :: current, acc)