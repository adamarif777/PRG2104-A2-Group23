package a2.analysis

import a2.model.{GroupShareResult, Row, TopNResult}

/** Unit tests for Distinction D3 single-pass streaming analysis. */
class StreamingSuite extends munit.FunSuite:

  private def makeRow(commodity: String, category: String, usdprice: Double): Row =
    Row(
      date = "2020-01-15",
      market = "Freetown",
      category = category,
      commodity = commodity,
      price = usdprice * 1000.0,
      usdprice = usdprice
    )

  test("D3 single-pass streaming matches Q1Analysis and Q2Analysis on the same rows") {
    val rows = List(
      makeRow("Rice", "cereals", 1.00),
      makeRow("Rice", "cereals", 2.00),
      makeRow("Yam", "cereals", 2.50),
      makeRow("Beans", "pulses", 1.234),
      makeRow("Beans", "pulses", 1.230),
      makeRow("Apple", "fruit", 1.231),
      makeRow("Oil", "oil", 3.00),
      makeRow("Salt", "seasoning", 0.50),
      makeRow("Sugar", "sugar", 2.00)
    )

    val (streamQ1, streamQ2) = StreamingAnalysis.runSinglePass(rows.iterator)
    assertEquals(streamQ1, Q1Analysis.run(rows))
    assertEquals(streamQ2, Q2Analysis.run(rows))
  }

  test("D3 handles an empty iterator cleanly without throwing") {
    val (q1, q2) = StreamingAnalysis.runSinglePass(Iterator.empty)
    assertEquals(q1, TopNResult(Nil))
    assertEquals(q2, GroupShareResult(Nil))
  }

  test("D3 processes 100,000 lazy rows in one pass and exhausts the iterator") {
    val totalRows = 100_000
    val stream: Iterator[Row] = Iterator.tabulate(totalRows) { i =>
      if i % 2 == 0 then makeRow("Rice", "cereals", 3.0)
      else makeRow("Oil", "oil", 1.0)
    }

    val (q1, q2) = StreamingAnalysis.runSinglePass(stream)
    // Hand calc: 50,000 Rice @ 3.0 -> mean 3.0, sum 150,000; 50,000 Oil @ 1.0 -> mean 1.0, sum 50,000
    // Grand total = 200,000 -> cereals share = 75.0%, oil share = 25.0%
    assert(!stream.hasNext)
    assertEquals(q1.items.map(x => (x._1, x._2)), List((1, "Rice"), (2, "Oil")))
    assertEqualsDouble(q1.items(0)._3, 3.0, 1e-6)
    assertEqualsDouble(q1.items(1)._3, 1.0, 1e-6)
    assertEquals(q2.items.map(_._1), List("cereals", "oil"))
    assertEqualsDouble(q2.items(0)._2, 75.0, 1e-6)
    assertEqualsDouble(q2.items(1)._2, 25.0, 1e-6)
  }