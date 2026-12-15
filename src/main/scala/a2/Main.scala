package a2

import a2.io.Loader
import a2.report.Report

/** Entry point: `sbt "run path/to/file.csv"` (default `data/dataset.csv`).
  *
  * Only wires the layers together. Standard output carries the report and nothing else;
  * errors go to standard error. The Coder adds Q1 to Q4 below the data-quality section.
  */
object Main:
  /** Exit status when the file cannot be loaded at all. */
  private val LoadFailure = 1

  /** Runs the program on `args(0)` or the default dataset. */
  def main(args: Array[String]): Unit =
    val path = args.headOption.getOrElse(Loader.DefaultPath)
    Loader.load(path) match
      case Left(error) =>
        Console.err.println(s"error: ${error.message}")
        sys.exit(LoadFailure)
      case Right(loaded) =>
        Report.dataQuality(loaded.quality).foreach(println)
