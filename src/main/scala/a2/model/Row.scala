package a2.model

/** Represents one accepted food-price record from the dataset.
 *
 * @param date      observation date (period)
 * @param market    market name
 * @param category  food category
 * @param commodity food commodity name
 * @param price     local currency price
 * @param usdprice  price in USD
 */
final case class Row(
                      date: String,
                      market: String,
                      category: String,
                      commodity: String,
                      price: Double,
                      usdprice: Double
                    )
