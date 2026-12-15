package a2.io

import a2.model.{LoadError, ParseError, Row}

/** The CSV column names this program uses. They must match `submission.json` exactly. */
object Columns:
  /** Observation date; the Q4 period. */
  val Date = "date"

  /** Market name; the Q3 and Q4 entity. */
  val Market = "market"

  /** Commodity group; the Q2 group. */
  val Category = "category"

  /** Commodity name; the Q1 entity. */
  val Commodity = "commodity"

  /** Price in local currency; Q3 attr2. */
  val Price = "price"

  /** Price in US dollars; the value in Q1 to Q4 and Q3 attr1. */
  val UsdPrice = "usdprice"

  /** Every column named in submission.json: each must be non-empty after trimming. */
  val Required: Vector[String] = Vector(Date, Market, Category, Commodity, Price, UsdPrice)

/** Positions of the used columns in the header, found once per file. */
private final case class ColumnIndex(
    date: Int,
    market: Int,
    category: Int,
    commodity: Int,
    price: Int,
    usdprice: Int
):
  /** The required columns paired with their positions, in [[Columns.Required]] order. */
  val required: Vector[(String, Int)] =
    Columns.Required.zip(Vector(date, market, category, commodity, price, usdprice))

/** Turns one CSV record into a [[Row]] or the first rule it breaks.
  *
  * Checks run in the brief's order: column count, then missing fields, then numbers.
  * Duplicates are detected by the loader, which knows the earlier accepted records.
  *
  * @param width the number of fields in the header
  */
final class RowDecoder private (width: Int, columns: ColumnIndex):

  /** Decodes record number `record` (1-based, after the header). */
  def decode(record: Int, csv: CsvRecord): Either[ParseError, Row] =
    val fields = csv.fields
    for
      _ <- Either.cond(fields.length == width, (), ParseError.WrongColumnCount(record, width, fields.length))
      _ <- columns.required
        .collectFirst { case (name, i) if fields(i).trim.isEmpty => ParseError.MissingField(record, name) }
        .toLeft(())
      price <- number(record, Columns.Price, fields(columns.price))
      usdprice <- number(record, Columns.UsdPrice, fields(columns.usdprice))
    yield Row(
      date = fields(columns.date).trim,
      market = fields(columns.market).trim,
      category = fields(columns.category).trim,
      commodity = fields(columns.commodity).trim,
      price = price,
      usdprice = usdprice
    )

  private def number(record: Int, column: String, raw: String): Either[ParseError, Double] =
    raw.trim.toDoubleOption.filter(_.isFinite).toRight(ParseError.BadNumber(record, column, raw))

object RowDecoder:
  /** Builds a decoder from the header fields, or reports the first missing column. */
  def fromHeader(path: String, header: Vector[String]): Either[LoadError, RowDecoder] =
    val positions = header.map(_.trim).zipWithIndex.toMap
    def find(name: String): Either[LoadError, Int] =
      positions.get(name).toRight(LoadError.MissingColumn(path, name))
    for
      date <- find(Columns.Date)
      market <- find(Columns.Market)
      category <- find(Columns.Category)
      commodity <- find(Columns.Commodity)
      price <- find(Columns.Price)
      usdprice <- find(Columns.UsdPrice)
    yield RowDecoder(header.length, ColumnIndex(date, market, category, commodity, price, usdprice))
