package taxdelta.general.web

import taxdelta.general.{CountryContext, FixtureTaxdeltaData}
import taxdelta.model.{Group, PercentileGroup, Schedule, TopGroup}
import taxdelta.web.{Format, GroupInfo, LeverValue, Policy}

/** Income tax rates by group for one country, current law vs a plan. Groups with no income have no rate (NaN). */
final case class CountryOutcome(sim: CountrySim, baseline: IndexedSeq[Double], proposed: IndexedSeq[Double]):
  private def agg(rates: IndexedSeq[Double], which: GroupInfo => Boolean): Double =
    val is = sim.groups.indices.filter(i => which(sim.groups(i)) && sim.groups(i).income > 0)
    val w = is.map(i => sim.groups(i).adults * sim.groups(i).income)
    if w.sum <= 0 then Double.NaN else is.lazyZip(w).map((i, wi) => rates(i) * wi).sum / w.sum

  def baselineRate(which: GroupInfo => Boolean): Double = agg(baseline, which)
  def proposedRate(which: GroupInfo => Boolean): Double = agg(proposed, which)
  def baselineAverageRate: Double = baselineRate(_ => true)
  def proposedAverageRate: Double = proposedRate(_ => true)

  /** Net revenue change as a share of pretax national income. */
  def revenueShareOfIncome: Double = proposedAverageRate - baselineAverageRate
  /** Net revenue change in one year, in billions of national currency (at the data year's prices). */
  def annualRevenue: Double = revenueShareOfIncome * sim.totalIncome / 1e9
  /** The change in each group's rate (NaN for groups with no income). */
  def delta: IndexedSeq[Double] = proposed.lazyZip(baseline).map(_ - _)

/** Runs the general model ([[CountryContext]]) for one country-year of the generated fixtures. The only
 *  instrument so far is the individual income tax; its schedule is the only lever ([[CountrySim.PitSchedule]]). */
final class CountrySim private (val data: FixtureTaxdeltaData):
  val c: CountryContext = CountryContext(data)
  import c.*
  private val model = c.mainModel
  private val gs: IndexedSeq[Group] = model.groups.toIndexedSeq

  def iso: String = data.iso
  def name: String = data.countryName
  def year: Int = data.year
  val currency: String = CountrySim.currencySymbol(iso)

  /** λ: the share of an adult's own pretax national income the schedule is applied to. */
  val baseShare: Double = model.parametersDouble(IndividualIncomeTaxCalibratedBaseShareOfIncome)
  /** Whether group incomes are known in adults' own incomes (the data's per-head amounts and the adult share). */
  val perAdult: Boolean = data.adultShareOfPopulation.isDefined
  val currentSchedule: Schedule = c.baselineIndividualIncomeTaxSchedule.get

  /** `pretaxIncome` is the data's per-head average (it sums to national income); `income` is an adult's own
   *  (the model's rebased average income), the income rates are shares of and schedules apply to. */
  val groups: IndexedSeq[GroupInfo] =
    val total = gs.map(_.size.toDouble).sum
    gs.map {
      case pg: PercentileGroup => GroupInfo(pg.percentileLowerBound, "", pg.size, pg.averageIncome, model.rebasedAverageIncome(pg))
      case tg: TopGroup =>
        // the top group is a percentile group too (P99.999–100 in the fixtures); recover its lower bound from its size
        val p = math.round((1 - tg.size / total) * 100 * 1000) / 1000.0
        GroupInfo(p, "", tg.size, tg.averageIncome, model.rebasedAverageIncome(tg))
    }
  /** National income in currency (sizes count everyone; per-head averages). */
  val totalIncome: Double = groups.map(g => g.adults * g.pretaxIncome).sum
  /** Average of an adult's own income. */
  val averageIncome: Double = groups.map(g => g.adults * g.income).sum / groups.map(_.adults).sum

  val xs: IndexedSeq[Double] = groups.indices.map(_.toDouble)
  val ticks: Seq[(Double, String)] = Format.groupTicks(groups)
  val labels: IndexedSeq[String] = groups.indices.map(Format.groupLabel(groups, _))
  def groupSub(i: Int): String =
    val g = groups(i)
    if g.income <= 0 then "No income in this group"
    else
      if perAdult then s"Average pretax national income ${Format.amount(g.income, currency)} per adult"
      else s"Average pretax national income ${Format.amount(g.income, currency)} (per head of population)"

  val current: Policy = Policy(Map(CountrySim.PitSchedule -> LeverValue.Sched(currentSchedule)))

  /** Starting points for a plan, relative to this country's own schedule and incomes. */
  val presets: Seq[(String, String, Policy)] =
    def plan(s: Schedule) = Policy(Map(CountrySim.PitSchedule -> LeverValue.Sched(s)))
    Seq(
      ("current", "Current law", current),
      // Thresholds apply to taxable income, λ × an adult's own income, so 10× the average adult's income is a
      // taxable threshold of λ × 10 × that average.
      ("top60", "60% top rate above 10× average income", plan(currentSchedule.withMinimumRateAbove(baseShare * 10 * averageIncome, 0.6))),
      ("plus1", "Every rate up 1 point", plan(currentSchedule.withRates(currentSchedule.rates.map(r => math.min(1.0, r + 0.01))))),
    )

  def run(p: Policy): CountryOutcome =
    val res = model.run(c.withIndividualIncomeTaxSchedule(p.schedule(CountrySim.PitSchedule)))(IndividualIncomeTax)
    def rates(f: taxdelta.model.Group => Double) = gs.map(g => if g.averageIncome <= 0 then Double.NaN else f(g))
    CountryOutcome(this, rates(res(_).baselineTaxRate), rates(res(_).reformedTaxRate))

object CountrySim:
  /** The id of the only lever, the income tax schedule (as in the Saez–Zucman simulator's links). */
  val PitSchedule = "pit.schedule"

  // Declared first: building the sims below reads them.
  private val euro = Set("AT", "BE", "CY", "DE", "EE", "ES", "FI", "FR", "GR", "HR", "IE", "IT", "LT", "LU", "LV", "MT", "NL", "PT", "SI", "SK")
  private val symbols: Map[String, String] = Map(
    "US" -> "$", "GB" -> "£", "JP" -> "¥", "KR" -> "₩", "IL" -> "₪", "TR" -> "₺", "CR" -> "₡",
    "AU" -> "A$", "CA" -> "C$", "NZ" -> "NZ$", "MX" -> "MX$",
    "CL" -> "CLP ", "CO" -> "COP ", "CZ" -> "CZK ", "DK" -> "DKK ", "HU" -> "HUF ", "IS" -> "ISK ", "NO" -> "NOK ",
    "PL" -> "PLN ", "SE" -> "SEK ", "CH" -> "CHF "
  )
  /** A prefix for amounts in the country's currency; the ISO country code where we don't know it. */
  def currencySymbol(iso: String): String = if euro(iso) then "€" else symbols.getOrElse(iso, iso + " ")

  /** The latest year with generated fixtures. */
  val Year: Int = FixtureTaxdeltaData.byYear.keySet.max

  private val sims: Map[String, CountrySim] =
    FixtureTaxdeltaData.byYear(Year).map((iso, d) => iso -> new CountrySim(d))

  /** Countries the general model supports, by name. */
  val countries: IndexedSeq[(String, String)] = sims.values.map(s => s.iso -> s.name).toIndexedSeq.sortBy(_._2)
  def apply(iso: String): Option[CountrySim] = sims.get(iso)
  val DefaultIso: String = if sims.contains("FR") then "FR" else countries.head._1
