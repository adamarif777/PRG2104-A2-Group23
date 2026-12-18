package a2.io

import a2.analysis.{Q1Analysis, Q2Analysis, Q3Analysis, Q4Analysis}
import a2.model.RejectKind

// ai-assisted: #6 (T)
class FixtureSuite extends munit.FunSuite:

  private val FixtureDir = "src/test/resources/fixtures/"

  private def loadFixture(name: String): Loaded =
    Loader.load(FixtureDir + name) match
      case Right(loaded) => loaded
      case Left(error)   => fail(error.message)

  test("messy fixture: blank line skipped and each bad record counted once") {
    // Hand calculation: 6 records (blank line not counted): Cassava, MissingCols,
    // EmptyMarket, BadNumber, Rice, repeated Cassava. Accepted = 2, rejected = 4,
    // one each of wrong_column_count, missing_field, bad_number, duplicate.
    val q = loadFixture("messy_fixture.csv").quality
    assertEquals(q.read, 6)
    assertEquals(q.accepted, 2)
    assertEquals(q.rejected, 4)
    assertEquals(q.countOf(RejectKind.WrongColumnCount), 1)
    assertEquals(q.countOf(RejectKind.MissingField), 1)
    assertEquals(q.countOf(RejectKind.BadNumber), 1)
    assertEquals(q.countOf(RejectKind.Duplicate), 1)
  }

  test("clean fixture: all 6 records accepted, quoted comma kept in category") {
    // Hand calculation: 6 valid records, 0 rejected.
    val loaded = loadFixture("clean_fixture.csv")
    assertEquals(loaded.quality.accepted, 6)
    assertEquals(loaded.quality.rejected, 0)
    assert(loaded.rows.exists(_.category == "meat, fish and eggs"))
  }

  test("Q1 on clean fixture: ties at 2 dp ordered by name") {
    // Hand calculation: each commodity appears once, so mean = usdprice.
    // Nuts 70, Peas 50, Fish 40, Beef 20, Beans 10 = Rice 10 (tie -> Beans first).
    val items = Q1Analysis.run(loadFixture("clean_fixture.csv").rows).items
    assertEquals(
      items.map(x => (x._1, x._2)),
      List((1, "Nuts"), (2, "Peas"), (3, "Fish"), (4, "Beef"), (5, "Beans"), (6, "Rice"))
    )
    assertEqualsDouble(items.head._3, 70.0, 1e-6)
  }

  test("Q2 on clean fixture: shares of grand total") {
    // Hand calculation: total = 10+10+20+40+50+70 = 200.
    // cereals and tubers 20/200 = 10%; meat, fish and eggs 60/200 = 30%;
    // pulses and nuts 120/200 = 60%.
    val items = Q2Analysis.run(loadFixture("clean_fixture.csv").rows).items
    assertEquals(items.map(_._1), List("cereals and tubers", "meat, fish and eggs", "pulses and nuts"))
    assertEqualsDouble(items(0)._2, 10.0, 1e-6)
    assertEqualsDouble(items(1)._2, 30.0, 1e-6)
    assertEqualsDouble(items(2)._2, 60.0, 1e-6)
  }

  test("Q3 on clean fixture: top 2 of 4 markets above mean local price") {
    // Hand calculation: k = ceil(0.35 * 4) = 2 -> Delta (70) and Gamma (50).
    // Mean local price = (1500 + 4000 + 6000 + 9000) / 4 = 5125; 9000 and 6000 both exceed it.
    val items = Q3Analysis.run(loadFixture("clean_fixture.csv").rows).items
    assertEquals(items.map(_._1), List("DeltaMarket", "GammaMarket"))
    assertEqualsDouble(items(0)._3, 9000.0, 1e-6)
    assertEqualsDouble(items(1)._3, 6000.0, 1e-6)
  }

  test("Q4 on clean fixture: five buckets of width 12") {
    // Hand calculation: min 10, max 70, width (70 - 10) / 5 = 12.
    // 10, 10, 20 -> bucket 0; 40 -> floor(30/12) = 2; 50 -> floor(40/12) = 3;
    // 70 -> floor(60/12) = 5, capped to 4. Counts = 3, 0, 1, 1, 1.
    val buckets = Q4Analysis.run(loadFixture("clean_fixture.csv").rows).buckets
    assertEquals(buckets.map(_._4), List(3, 0, 1, 1, 1))
    assertEqualsDouble(buckets.head._2, 10.0, 1e-6)
    assertEqualsDouble(buckets.last._3, 70.0, 1e-6)
  }
