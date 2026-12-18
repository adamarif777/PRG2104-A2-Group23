package a2.model

final case class Row(
                      date: String,
                      market: String,
                      category: String,
                      commodity: String,
                      price: Double,
                      usdprice: Double
                    )
