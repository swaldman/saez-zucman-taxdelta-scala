package taxdelta.web

/** Display information about one income group, in model order.
 *  @param percentile    lower bound of the g-percentile; for a top-N group (Saez–Zucman's top 400), N, shown as "Top N"
 *  @param label         the top-N group's label ("400"); empty for percentile groups
 *  @param adults        the group's size
 *  @param pretaxIncome  average pretax national income as the data give it (the ranking variable)
 *  @param income        the rate denominator: the model's rebased average income */
final case class GroupInfo(percentile: Double, label: String, adults: Double, pretaxIncome: Double, income: Double)
