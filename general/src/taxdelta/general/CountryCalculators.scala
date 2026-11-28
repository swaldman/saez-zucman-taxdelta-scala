package taxdelta.general

import taxdelta.model.{ExcessCurve,Group,Schedule}

/** The general model's instruments, written to tolerate the general case. Compare core's
 *  `SaezZucman2019Calculators`. */
class CountryCalculators[C <: CountryContext & Singleton](val context : C):

  import context.*

  /** Group average income scaled by the data's rebase factor (1 for the general data, so no change). */
  def rebaser( factor : Group => Double ) : AverageIncomeRebaser =
    new AverageIncomeRebaser:
      override def apply( g : Group, model : Model ) : Double = g.averageIncome * factor(g)
      override def requires : Set[InputLabel] = Set.empty

  /** The individual income tax, with the schedule as its only lever:
   *
   *    rate(g) = max( current(g) + [S_new(g) − S_base(g)] / y(g), 0 )
   *
   *  where S(g) is a schedule's average tax on the group's calibrated base, the group's pretax income scaled by
   *  λ (`IndividualIncomeTaxCalibratedBaseShareOfIncome`), and current(g) is the observed effective rate. At
   *  baseline S_new = S_base, so the rate is the observed one. Groups with no income (P0–5 in most countries)
   *  keep their current rate, since a rate on no income is undefined and no schedule takes anything from them.
   *  No crowd-out yet: there are no national income tax or VAT instruments to crowd it out. */
  object IndividualIncomeTaxInstrument extends Instrument.Unified:
    private def computeTaxRate(
      baselineSchedule                : Schedule,
      schedule                        : Schedule,
      calibratedBaseShareOfIncome     : Double,
      effectiveIncomeTaxShareOfIncome : Double,
      incomeExcessCurve               : ExcessCurve,
      averageIncome                   : Double
    ) : Double =
      if averageIncome <= 0 || (schedule eq baselineSchedule) then effectiveIncomeTaxShareOfIncome
      else
        val base   = ScaledExcessCurve(incomeExcessCurve, calibratedBaseShareOfIncome)
        val change = schedule.averageTax(base) - baselineSchedule.averageTax(base)
        math.max(effectiveIncomeTaxShareOfIncome + change / averageIncome, 0)

    protected def taxRate( model : Model, counterfactual : Option[Counterfactual] )( prev : Map[LabelInstrument,Map[Group,Instrument.Result]] )( g : Group ) : Double =
      computeTaxRate(
        baselineSchedule                = model.orPreferAs[Schedule](None)(IndividualIncomeTaxSchedule),
        schedule                        = model.orPreferAs[Schedule](counterfactual)(IndividualIncomeTaxSchedule),
        calibratedBaseShareOfIncome     = model.parametersDouble(IndividualIncomeTaxCalibratedBaseShareOfIncome),
        effectiveIncomeTaxShareOfIncome = model.dataDouble(EffectiveIncomeTaxShareOfIncome)(g),
        incomeExcessCurve               = model.dataOtherAs[ExcessCurve](IncomeExcessCurve)(g),
        averageIncome                   = model.rebasedAverageIncome(g)
      )

    override val requires : Set[InputLabel] = Set(
      IndividualIncomeTaxCalibratedBaseShareOfIncome,
      EffectiveIncomeTaxShareOfIncome,
      IncomeExcessCurve,
      IndividualIncomeTaxSchedule
    )
