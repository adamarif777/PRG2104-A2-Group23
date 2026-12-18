package a2.analysis

import a2.model.Row

//Unit tests for Q1–Q4 analyses with hand-calculated expected values.
class AnalysisSuite extends munit.FunSuite:

  private def makeRow(
                       market: String = "Freetown",
                       category: String = "cereals",
                       commodity: String = "Rice",
                       price: Double = 100.0,
                       usdprice: Double = 1.0
                     ): Row =
    Row(
      date = "2020-01-15",
      market = market,
      category = category,
      commodity = commodity,
      price = price,
      usdprice = usdprice
    )
   
  test("Q1 returns top 6 commodities by mean usdprice with 2-dp alphabetical tie-breaking") {
    val rows = List(
      makeRow(commodity = "Rice", usdprice = 1.00),
      makeRow(commodity = "Rice", usdprice = 2.00),
      makeRow(commodity = "Yam", usdprice = 2.50),
      makeRow(commodity = "Beans", usdprice = 1.234),
      makeRow(commodity = "Beans", usdprice = 1.230),
      makeRow(commodity = "Apple", usdprice = 1.231),
      makeRow(commodity = "Oil", usdprice = 3.00),
      makeRow(commodity = "Salt", usdprice = 0.50),
      makeRow(commodity = "Sugar", usdprice = 2.00)
    )

    // Hand calculation (N = 6):
    // Commodity means: Oil = 3.00, Yam = 2.50, Sugar = 2.00, Rice = (1.00 + 2.00) / 2 = 1.50,
    // Beans = (1.234 + 1.230) / 2 = 1.232 (1.23 at 2 d.p.), Apple = 1.231 (1.23 at 2 d.p.), Salt = 0.50.
    // Tie at 1.23 resolved lexicographically ("Apple" before "Beans"); Salt excluded beyond rank 6.
    val result = Q1Analysis.run(rows).items
    assertEquals(result.map(x => (x._1, x._2)), List(
      (1, "Oil"),
      (2, "Yam"),
      (3, "Sugar"),
      (4, "Rice"),
      (5, "Apple"),
      (6, "Beans")
    ))
    assertEqualsDouble(result(4)._3, 1.231, 1e-6)
    assertEqualsDouble(result(5)._3, 1.232, 1e-6)
  }

  test("Q2 computes percentage share of grand total sorted by category ascending") {
    val rows = List(
      makeRow(category = "vegetables", usdprice = 2.0),
      makeRow(category = "cereals", usdprice = 2.0),
      makeRow(category = "cereals", usdprice = 3.0),
      makeRow(category = "oil", usdprice = 3.0)
    )

    // Hand calculation (AGG = percentage share of grand total):
    // Grand total usdprice = 2.0 + 2.0 + 3.0 + 3.0 = 10.0.
    // Category shares (ascending key order): cereals = 5.0 / 10.0 = 50.0%,
    // oil = 3.0 / 10.0 = 30.0%, vegetables = 2.0 / 10.0 = 20.0%.
    val result = Q2Analysis.run(rows).items
    assertEquals(result.map(_._1), List("cereals", "oil", "vegetables"))
    assertEqualsDouble(result(0)._2, 50.0, 1e-6)
    assertEqualsDouble(result(1)._2, 30.0, 1e-6)
    assertEqualsDouble(result(2)._2, 20.0, 1e-6)
  }

  test("Q3 takes top 35% (ceil) markets by usdprice mean and filters local price above all-market mean") {
    val rows = List(
      makeRow(market = "M1", usdprice = 4.0, price = 30.0),
      makeRow(market = "M2", usdprice = 3.0, price = 25.0),
      makeRow(market = "M3", usdprice = 2.0, price = 25.0),
      makeRow(market = "M4", usdprice = 1.0, price = 0.0)
    )

    // Hand calculation (P = 35%):
    // Top ceil(4 * 0.35) = 2 markets by mean usdprice: M1 (4.0) and M2 (3.0).
    // Global mean local price = (30.0 + 25.0 + 25.0 + 0.0) / 4 = 20.0.
    // Both M1 (30.0 > 20.0) and M2 (25.0 > 20.0) satisfy the threshold filter.
    val result = Q3Analysis.run(rows).items
    assertEquals(result.map(_._1), List("M1", "M2"))
    assertEqualsDouble(result(0)._2, 4.0, 1e-6)
    assertEqualsDouble(result(0)._3, 30.0, 1e-6)
    assertEqualsDouble(result(1)._2, 3.0, 1e-6)
    assertEqualsDouble(result(1)._3, 25.0, 1e-6)
  }

  test("Q4 distributes usdprice values into 5 equal-width buckets including max in bucket 4") {
    val rows = List(0.0, 1.5, 2.0, 5.5, 9.9, 10.0).map(p => makeRow(usdprice = p))

    // Hand calculation (5 equal-width buckets):
    // Range = [0.0, 10.0], bucket width = (10.0 - 0.0) / 5 = 2.0.
    // Counts: [0.0, 2.0) -> 2 (0.0, 1.5); [2.0, 4.0) -> 1 (2.0); [4.0, 6.0) -> 1 (5.5);
    // [6.0, 8.0) -> 0; [8.0, 10.0] -> 2 (9.9, 10.0, inclusive upper bound).
    val buckets = Q4Analysis.run(rows).buckets
    assertEquals(buckets.map(_._4), List(2, 1, 1, 0, 2))
    assertEqualsDouble(buckets.head._2, 0.0, 1e-6)
    assertEqualsDouble(buckets.last._3, 10.0, 1e-6)
  }

  test("Q4 places all rows in bucket 0 when max equals min") {
    val rows = List(5.0, 5.0, 5.0).map(p => makeRow(usdprice = p))

    // Hand calculation: all three values are 5.0, so max = min and every row
    // goes in bucket 0. Counts = 3, 0, 0, 0, 0.
    val buckets = Q4Analysis.run(rows).buckets
    assertEquals(buckets.map(_._4), List(3, 0, 0, 0, 0))
  }
