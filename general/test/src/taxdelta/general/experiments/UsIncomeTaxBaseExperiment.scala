package taxdelta.general.experiments

import taxdelta.general.{GroupExcessCurve, ScaledExcessCurve}
import taxdelta.model.*

/** How well does the general model's income tax method approximate Saez–Zucman's, where both can be run?
 *
 *  Everything here uses the Saez–Zucman 2018 US data (core's `SaezZucman2019Context`), so the only difference
 *  between rows is the method. The reference is core's income tax instrument: the schedule applied to IRS-based
 *  taxable-income excess curves (databig `taxinc_*`), with capital gains and dividends walled off from bracket
 *  changes. The approximations see only what the general model sees for other countries: each group's pretax
 *  income (threshold and average, as `GroupExcessCurve`) and its observed income tax rate.
 *
 *   - stretch (the general model today): taxable = λ·x, λ calibrated to total revenue.
 *   - shift+stretch: taxable = λ·max(x − A, 0); A fitted to the baseline schedule's rates by group, λ to total revenue.
 *   - IRS curves, no carve-out: core's curves without the capital gains and dividends correction.
 *   - … + carve-out: the stretch methods with core's correction, which walls each group's capital gains and
 *     dividends (their share of AGI) off from bracket changes. This needs the fiscal income composition by group.
 *
 *  Calibrations target what the federal schedule collects on the IRS curves, not observed revenue (see
 *  `scheduleRevenue`), so they differ from the reference only in the shape of the base.
 *
 *  Run: ./mill general.jvm.test.runMain taxdelta.general.experiments.UsIncomeTaxBaseExperiment */
object UsIncomeTaxBaseExperiment:

  val c = SaezZucman2019Context()
  import c.*
  val model = c.mainModel
  val gs : IndexedSeq[Group] = model.groups.toIndexedSeq

  val n  : Map[Group,Double] = gs.map(g => g -> g.size.toDouble).toMap
  val y  : Map[Group,Double] = gs.map(g => g -> model.rebasedAverageIncome(g)).toMap // SZ's rate denominator
  val observed : Map[Group,Double] = gs.map(g => g -> model.dataDouble(EffectiveIncomeTaxShareOfIncome)(g)).toMap
  val irsCurve : Map[Group,ExcessCurve] = gs.map(g => g -> model.dataOtherAs[ExcessCurve](IncomeExcessCurve)(g)).toMap
  val totalIncome = gs.map(g => n(g) * y(g)).sum

  /** Pretax curves, built only from thresholds and averages, as the general model builds them. Groups are sorted
   *  by threshold; the top 400 sit inside P99.999–100 in the data, so we let them bound it. */
  val pretaxCurve : Map[Group,ExcessCurve] =
    val sorted = gs.sortBy(_.minIncome)
    sorted.indices.map { i =>
      val g = sorted(i)
      val upper = sorted.lift(i + 1).map(_.minIncome).filter(_ > g.minIncome)
      g -> (GroupExcessCurve(g.minIncome, if g.isInstanceOf[TopGroup] then None else upper, g.averageIncome) : ExcessCurve)
    }.toMap

  /** The excess curve of λ·max(x − A, 0): for t ≥ 0, λ·X(A + t/λ). */
  final case class ShiftStretch( u : ExcessCurve, allowance : Double, lambda : Double ) extends ExcessCurve:
    def excessFromThreshold( t : Double ) : Double = lambda * u.excessFromThreshold(allowance + math.max(t, 0) / lambda)

  val baseSchedule : Schedule = model.baseline.leversOtherAs[Schedule](IndividualIncomeTaxSchedule)
  val observedRevenue = gs.map(g => n(g) * observed(g) * y(g)).sum

  /** What the federal schedule collects on the IRS curves. SZ's observed rates (ditax) also include, it seems,
   *  state and local income taxes, which the federal schedule doesn't model; calibrating to observed revenue
   *  would inflate every calibrated method by that ratio (k below). So we calibrate to this instead. */
  val scheduleRevenue = gs.map(g => n(g) * baseSchedule.averageTax(irsCurve(g))).sum

  /** Share of each group's fiscal income (AGI) that is capital gains or dividends: walled off from bracket changes. */
  val preferredShare : Map[Group,Double] = gs.map { g =>
    val agi = model.dataDouble(FiscalIncomeIncludingCapitalGains)(g)
    g -> (if agi > 0 then (model.dataDouble(FiscalCapitalGains)(g) + model.dataDouble(FiscalDividends)(g)) / agi else 0.0)
  }.toMap

  def totalTax( s : Schedule, curve : Group => ExcessCurve ) = gs.map(g => n(g) * s.averageTax(curve(g))).sum

  /** Solves f(x) = target for increasing f on [lo, hi] by bisection. */
  def solve( f : Double => Double, target : Double, lo0 : Double = 1e-4, hi0 : Double = 4.0 ) : Double =
    var (lo, hi) = (lo0, hi0)
    for _ <- 0 until 200 do
      val mid = (lo + hi) / 2
      if f(mid) < target then lo = mid else hi = mid
    (lo + hi) / 2

  // ---- calibrations -----------------------------------------------------------------------------------------
  val lambda = solve(l => totalTax(baseSchedule, g => ScaledExcessCurve(pretaxCurve(g), l)), scheduleRevenue)
  val k      = observedRevenue / scheduleRevenue

  /** Income-weighted squared error of baseline rates against the schedule's rates on the IRS curves. */
  def fitError( curve : Group => ExcessCurve ) : Double =
    gs.map(g => n(g) * y(g) * math.pow((baseSchedule.averageTax(curve(g)) - baseSchedule.averageTax(irsCurve(g))) / y(g), 2)).sum / totalIncome

  val (allowance, lambdaShifted) =
    val fits = (0 to 120).map(_ * 1000.0).map { a =>
      val l = solve(l => totalTax(baseSchedule, g => ShiftStretch(pretaxCurve(g), a, l)), scheduleRevenue)
      (a, l, fitError(g => ShiftStretch(pretaxCurve(g), a, l)))
    }
    val best = fits.minBy(_._3)
    (best._1, best._2)

  // ---- methods: each gives the reformed rate of every group for a schedule ------------------------------------
  type Method = Schedule => Map[Group,Double]

  def viaCurves( curve : Group => ExcessCurve, carveOut : Boolean = false ) : Method = s =>
    gs.map { g =>
      val change = (s.averageTax(curve(g)) - baseSchedule.averageTax(curve(g))) * (if carveOut then 1 - preferredShare(g) else 1)
      g -> math.max(observed(g) + change / y(g), 0)
    }.toMap

  val reference : Method = s =>
    val r = model.run(Counterfactual(leversOther = Map(IndividualIncomeTaxSchedule -> s)))(IndividualIncomeTax)
    gs.map(g => g -> r(g).reformedTaxRate).toMap

  val methods : Seq[(String, Method)] = Seq(
    "SZ reference"                -> reference,
    "IRS curves, no carve-out"    -> viaCurves(irsCurve),
    "stretch (general model)"     -> viaCurves(g => ScaledExcessCurve(pretaxCurve(g), lambda)),
    "shift+stretch"               -> viaCurves(g => ShiftStretch(pretaxCurve(g), allowance, lambdaShifted)),
    "stretch + carve-out"         -> viaCurves(g => ScaledExcessCurve(pretaxCurve(g), lambda), carveOut = true),
    "shift+stretch + carve-out"   -> viaCurves(g => ShiftStretch(pretaxCurve(g), allowance, lambdaShifted), carveOut = true),
  )

  // ---- reforms ------------------------------------------------------------------------------------------------
  val averageIncome = totalIncome / gs.map(n).sum
  def presetSchedule( key : String ) : Schedule = c.counterfactuals.all(key).leversOther(IndividualIncomeTaxSchedule).downcast[Schedule]
  val reforms : Seq[(String, Schedule)] = Seq(
    "60% above 10× avg income" -> baseSchedule.withMinimumRateAbove(10 * averageIncome, 0.6),
    "every rate +1 point"      -> baseSchedule.withRates(baseSchedule.rates.map(_ + 0.01)),
    "bottom rate 12% → 10%"    -> baseSchedule.withRates(baseSchedule.rates.updated(0, 0.10)),
    "Obama schedule"           -> presetSchedule("obama"),
    "Sanders schedule"         -> presetSchedule("sanders"),
    "Warren schedule"          -> presetSchedule("warren"),
  )

  // ---- reporting ----------------------------------------------------------------------------------------------
  def percentile( g : Group ) : Double = g match
    case pg : PercentileGroup => pg.percentileLowerBound
    case _ : TopGroup         => 100.0
  val bands : Seq[(String, Group => Boolean)] = Seq(
    "P0–50"     -> (g => percentile(g) < 50),
    "P50–90"    -> (g => percentile(g) >= 50 && percentile(g) < 90),
    "P90–99"    -> (g => percentile(g) >= 90 && percentile(g) < 99),
    "P99–99.9"  -> (g => percentile(g) >= 99 && percentile(g) < 99.9 - 1e-9),
    "P99.9–100" -> (g => percentile(g) >= 99.9 - 1e-9),
  )
  def avg( rates : Map[Group,Double], which : Group => Boolean ) =
    val sel = gs.filter(which)
    sel.map(g => n(g) * y(g) * rates(g)).sum / sel.map(g => n(g) * y(g)).sum
  def pp( x : Double ) = f"${x * 100}%+.2f"

  def main( args : Array[String] ) : Unit =
    println(f"Observed income tax (ditax): ${observedRevenue / totalIncome * 100}%.2f%% of income (pretax plus taxable gains); " +
      f"the federal schedule on IRS curves: ${scheduleRevenue / totalIncome * 100}%.2f%% (ratio $k%.3f)")
    println(f"Calibrated to the latter: λ = $lambda%.4f (stretch); A = $$${allowance}%.0f per adult, λ = $lambdaShifted%.4f (shift+stretch)")
    println(f"Baseline schedule tax by group vs on IRS curves (income-weighted RMS, points of income): " +
      f"stretch ${math.sqrt(fitError(g => ScaledExcessCurve(pretaxCurve(g), lambda))) * 100}%.2f, " +
      f"shift+stretch ${math.sqrt(fitError(g => ShiftStretch(pretaxCurve(g), allowance, lambdaShifted))) * 100}%.2f")
    println()
    println("Capital gains and dividends, share of fiscal income (AGI), by band:")
    for (b, w) <- bands do
      val sel = gs.filter(w)
      println(f"  $b%-10s ${sel.map(g => n(g) * preferredShare(g) * model.dataDouble(FiscalIncomeIncludingCapitalGains)(g)).sum / sel.map(g => n(g) * model.dataDouble(FiscalIncomeIncludingCapitalGains)(g)).sum}%.3f")
    println()
    println("Implied taxable share of income, IRS taxable income / (pretax + taxable gains), by band:")
    for (b, w) <- bands do
      val sel = gs.filter(w)
      println(f"  $b%-10s ${sel.map(g => n(g) * irsCurve(g).excessFromThreshold(0)).sum / sel.map(g => n(g) * y(g)).sum}%.3f")
    println()
    for (rname, s) <- reforms do
      println(s"== $rname: change in income tax, points of income (revenue = all groups)")
      println(f"  ${"method"}%-28s ${"revenue"}%9s" + bands.map((b, _) => f"$b%10s").mkString)
      for (mname, m) <- methods do
        val r = m(s)
        val delta = (w : Group => Boolean) => avg(r, w) - avg(observed, w)
        println(f"  $mname%-28s ${pp(delta(_ => true))}%9s" + bands.map((_, w) => f"${pp(delta(w))}%10s").mkString)
      println()
