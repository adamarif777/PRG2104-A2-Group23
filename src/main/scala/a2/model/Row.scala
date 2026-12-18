package a2.model

// ai-assisted: #2 (B)
final case class Row(
                      date: String,
                      market: String,
                      category: String,
                      commodity: String,
                      price: Double,
                      usdprice: Double
                    )
