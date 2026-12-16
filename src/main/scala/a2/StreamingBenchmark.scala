package a2

import a2.analysis.{Q1Analysis, Q2Analysis, StreamingAnalysis}
import a2.io.{Csv, Loader, RowDecoder}
import a2.model.{GroupShareResult, Row, TopNResult}
import java.nio.charset.CodingErrorAction
import scala.io.{Codec, Source}
import scala.util.Using

/** Benchmark runner for Distinction D3 comparing single-pass `Iterator` streaming vs `List` loading. */
object StreamingBenchmark:

  private val NanosPerMilli: Double = 1_000_000.0

  private def utf8: Codec =
    Codec.UTF8
      .onMalformedInput(CodingErrorAction.REPLACE)
      .onUnmappableCharacter(CodingErrorAction.REPLACE)

  /** Runs both the streaming `Iterator` version and the `List` version on a CSV file.
   *
   * @param args optional first element specifying the CSV path (defaults to `data/dataset.csv`)
   */
  def main(args: Array[String]): Unit =
    val path = args.headOption.getOrElse(Loader.DefaultPath)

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

  /** Streams accepted rows via `Csv.records` and `RowDecoder` without collecting a `List`. */
  def runStreaming(path: String): Either[String, (TopNResult, GroupShareResult)] =
    Using(Source.fromFile(path)(using utf8)) { source =>
      val records = Csv.records(source.getLines())
      if !records.hasNext then Left(s"Empty CSV file: $path")
      else
        RowDecoder.fromHeader(path, records.next().fields) match
          case Left(err) => Left(err.message)
          case Right(decoder) =>
            val rows: Iterator[Row] =
              records.zipWithIndex.flatMap { case (record, i) =>
                decoder.decode(i + 1, record).toOption
              }
            Right(StreamingAnalysis.runSinglePass(rows))
    }.toEither.left
      .map(e => Option(e.getMessage).getOrElse(e.getClass.getSimpleName))
      .flatten

  /** Loads accepted rows via `Loader.load` into a `List[Row]` before running Q1 and Q2. */
  def runList(path: String): Either[String, (TopNResult, GroupShareResult)] =
    Loader.load(path).left.map(_.message).map { loaded =>
      val rows: List[Row] = loaded.rows.toList
      (Q1Analysis.run(rows), Q2Analysis.run(rows))
    }