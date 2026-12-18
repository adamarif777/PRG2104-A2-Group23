package a2.io

import a2.model.RejectKind

// Tests for malformed CSV records handled by Loader.
class LoaderSuite extends munit.FunSuite:

  private val header =
    "date,market,category,commodity,price,usdprice"

  private val validRow =
    "2020-01-15,Freetown,cereals,Rice,1000,1.00"

  test("Loader rejects records with the wrong number of columns") {
    val wrongColumnRow =
      "2020-01-15,Freetown,cereals,Rice,1000"

    val result = Loader.loadLines(
      "wrong_columns.csv",
      Iterator(header, wrongColumnRow, validRow)
    )

    val loaded = result match
      case Right(value) => value
      case Left(error)  => fail(error.message)

    // Hand calculation: 2 records read, 1 accepted, 1 rejected.
    assertEquals(loaded.quality.read, 2)
    assertEquals(loaded.quality.accepted, 1)
    assertEquals(loaded.quality.rejected, 1)
    assertEquals(
      loaded.quality.countOf(RejectKind.WrongColumnCount),
      1
    )
    assertEquals(loaded.rows.size, 1)
  }

  test("Loader rejects missing required fields and invalid numbers") {
    val missingMarket =
      "2020-01-15,,cereals,Rice,1000,1.00"

    val invalidNumber =
      "2020-01-15,Freetown,cereals,Beans,1000,abc"

    val result = Loader.loadLines(
      "invalid_records.csv",
      Iterator(header, missingMarket, invalidNumber, validRow)
    )

    val loaded = result match
      case Right(value) => value
      case Left(error)  => fail(error.message)

    // Hand calculation: 3 records read, 1 accepted, 2 rejected.
    // One missing market field and one invalid usdprice value.
    assertEquals(loaded.quality.read, 3)
    assertEquals(loaded.quality.accepted, 1)
    assertEquals(loaded.quality.rejected, 2)
    assertEquals(
      loaded.quality.countOf(RejectKind.MissingField),
      1
    )
    assertEquals(
      loaded.quality.countOf(RejectKind.BadNumber),
      1
    )
    assertEquals(loaded.rows.size, 1)
  }
