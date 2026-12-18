package a2

import a2.analysis.{Q1Analysis, Q2Analysis, Q3Analysis, Q4Analysis}
import a2.io.Loader
import a2.model.{Analysis, AnalysisResult}
import a2.report.Report

object Main:
  //Exit status when the file cannot be loaded at all.
  private val LoadFailure = 1

  private val Analyses: List[Analysis[AnalysisResult]] =
    List(Q1Analysis, Q2Analysis, Q3Analysis, Q4Analysis)

  //Runs the program on `args(0)` or the default dataset.
  // ai-assisted: #8 (D)
  def main(args: Array[String]): Unit =
    val path = args.headOption.getOrElse(Loader.DefaultPath)
    Loader.load(path) match
      case Left(error) =>
        Console.err.println(s"error: ${error.message}")
        sys.exit(LoadFailure)
      case Right(loaded) =>
        Report.dataQuality(loaded.quality).foreach(println)
        Analyses.foreach { analysis =>
          // ai-assisted: #4 (D)
          Report.section(analysis.name, analysis.run(loaded.rows)).foreach(println)
        }
