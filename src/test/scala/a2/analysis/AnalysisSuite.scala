package a2.analysis

import a2.model.Row

/** Unit tests for Q1–Q4 analyses with hand-calculated expected values. */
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
      makeRow(commodity = "Rice", usdprice = 2.00),    // mean = 3.00 / 2 = 1.50
      makeRow(commodity = "Yam", usdprice = 2.50),     // mean = 2.50
      makeRow(commodity = "Beans", usdprice = 1.234),
      makeRow(commodity = "Beans", usdprice = 1.230),  // mean = 2.464 / 2 = 1.232 -> 1.23 at 2 dp
      makeRow(commodity = "Apple", usdprice = 1.231),  // mean = 1.231 -> 1.23 at 2 dp (ties Beans; "Apple" < "Beans")
      makeRow(commodity = "Oil", usdprice = 3.00),     // mean = 3.00
      makeRow(commodity = "Salt", usdprice = 0.50),    // mean = 0.50 (7th -> dropped)
      makeRow(commodity = "Sugar", usdprice = 2.00)    // mean = 2.00
    )

    val result = Q1Analysis.run(rows).items
    // Hand calc: sorted desc (ties at 2 dp asc by name), top 6:
    // 1: Oil (3.00), 2: Yam (2.50), 3: Sugar (2.00), 4: Rice (1.50), 5: Apple (1.231), 6: Beans (1.232)
    assertEquals(result.map(x => (x._1, x._2)), List(
      (1, "Oil"),
      (2, "Yam"),
      (3, "Sugar"),
      (4, "Rice"),
      (5, "Apple"),
      (6, "Beans")
    ))
    assertEqualsDouble(result(4)._3, 1.231, 1e-6) // Apple mean = 1.231
    assertEqualsDouble(result(5)._3, 1.232, 1e-6) // Beans mean = (1.234 + 1.230) / 2 = 1.232
  }

  test("Q2 computes percentage share of grand total sorted by category ascending") {
    val rows = List(
      makeRow(category = "vegetables", usdprice = 2.0),
      makeRow(category = "cereals", usdprice = 2.0),
      makeRow(category = "cereals", usdprice = 3.0),
      makeRow(category = "oil", usdprice = 3.0)
    )

    val result = Q2Analysis.run(rows).items
    // Hand calc: grand total = 2 + 2 + 3 + 3 = 10.0
    // cereals: 5/10*100 = 50.0%, oil: 3/10*100 = 30.0%, vegetables: 2/10*100 = 20.0%
    assertEquals(result.map(_._1), List("cereals", "oil", "vegetables"))
    assertEqualsDouble(result(0)._2, 50.0, 1e-6) // 5.0 / 10.0 * 100 = 50.0
    assertEqualsDouble(result(1)._2, 30.0, 1e-6) // 3.0 / 10.0 * 100 = 30.0
    assertEqualsDouble(result(2)._2, 20.0, 1e-6) // 2.0 / 10.0 * 100 = 20.0
  }

  test("Q3 takes top 35% (ceil) markets by usdprice mean and filters local price above all-market mean") {
    val rows = List(
      makeRow(market = "M1", usdprice = 4.0, price = 30.0), // a1 = 4.0, a2 = 30.0
      makeRow(market = "M2", usdprice = 3.0, price = 25.0), // a1 = 3.0, a2 = 25.0
      makeRow(market = "M3", usdprice = 2.0, price = 25.0), // a1 = 2.0, a2 = 25.0 (outside top 2)
      makeRow(market = "M4", usdprice = 1.0, price = 0.0)   // a1 = 1.0, a2 = 0.0
    )

    val result = Q3Analysis.run(rows).items
    // Hand calc: 4 markets -> k = ceil(0.35 * 4) = ceil(1.4) = 2 -> top 2 are M1, M2
    // Overall a2 mean across ALL 4 markets = (30 + 25 + 25 + 0) / 4 = 20.0
    // Filter a2 > 20.0: M1 (30 > 20, keep), M2 (25 > 20, keep)
    assertEquals(result.map(_._1), List("M1", "M2"))
    assertEqualsDouble(result(0)._2, 4.0, 1e-6)  // M1 a1 = 4.0
    assertEqualsDouble(result(0)._3, 30.0, 1e-6) // M1 a2 = 30.0
    assertEqualsDouble(result(1)._2, 3.0, 1e-6)  // M2 a1 = 3.0
    assertEqualsDouble(result(1)._3, 25.0, 1e-6) // M2 a2 = 25.0
  }

  test("Q4 distributes usdprice values into 5 equal-width buckets including max in bucket 4") {
    val rows = List(0.0, 1.5, 2.0, 5.5, 9.9, 10.0).map(p => makeRow(usdprice = p))

    val buckets = Q4Analysis.run(rows).buckets
    // Hand calc: min = 0.0, max = 10.0, width = (10 - 0) / 5 = 2.0
    // b0 [0,2): {0.0, 1.5} -> 2; b1 [2,4): {2.0} -> 1; b2 [4,6): {5.5} -> 1; b3 [6,8): {} -> 0; b4 [8,10]: {9.9, 10.0} -> 2
    assertEquals(buckets.map(_._4), List(2, 1, 1, 0, 2))
    assertEqualsDouble(buckets.head._2, 0.0, 1e-6) // bucket 0 lower = 0.0
    assertEqualsDouble(buckets.last._3, 10.0, 1e-6) // bucket 4 upper = 10.0
  }

  test("Q4 places all rows in bucket 0 when max equals min") {
    val rows = List(5.0, 5.0, 5.0).map(p => makeRow(usdprice = p))

    val buckets = Q4Analysis.run(rows).buckets
    // Hand calc: min = 5.0, max = 5.0, width = 0.0 -> all 3 rows in bucket 0
    assertEquals(buckets.map(_._4), List(3, 0, 0, 0, 0))
  }
