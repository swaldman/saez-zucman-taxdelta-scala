package taxdelta.general

import taxdelta.model.{Group,Schedule}

/** The general model for one country-year: the analog of core's `SaezZucman2019Context`, with the data passed
 *  in rather than read from `SaezZucman2019DataBridge`. Any `TaxdeltaData` will do; `FixtureTaxdeltaData(year,
 *  iso)` gives the generated countries.
 *
 *  Instruments are included only where the data support them (every input they require is present), so
 *  `mainModel` can be built for any country; `instrumentsAvailable` says which it has.
 *
 *  `parameterOverrides` are keyed by parameter name, as in core, e.g.
 *  `Map("IndividualIncomeTaxCalibratedBaseShareOfIncome" -> 0.5)`. */
class CountryContext( val data : TaxdeltaData, parameterOverrides : Map[String,Any] = Map.empty ) extends CountryLabels:

  /* Parameters: from the data, unless overridden */
  private lazy val _defaultParametersDouble : Map[LPDouble,Double] =
    data.paramIndividualIncomeTaxCalibratedBaseShareOfIncome.map(IndividualIncomeTaxCalibratedBaseShareOfIncome -> _).toMap
  // defs returning private vals, as in core, so subclasses can override without rebuilding the maps
  def defaultParametersDouble = _defaultParametersDouble

  val overrideParametersDouble = findOverrideParametersDouble(parameterOverrides)
  val unparsedParameterOverrides = parameterOverrides.keySet -- overrideParametersDouble.keySet.map(_.toString)
  require(unparsedParameterOverrides.isEmpty, "The following keys of parameterOverrides were unrecognized, or else their values were not of their expected type: " + unparsedParameterOverrides)

  lazy val parametersDouble : Map[LPDouble,Double] = defaultParametersDouble ++ overrideParametersDouble

  /* Per-group data */
  private lazy val _dataDouble : Map[LDDouble,Map[Group,Double]] =
    data.dataEffectiveIncomeTaxShareOfIncome.map(EffectiveIncomeTaxShareOfIncome -> _).toMap
  private lazy val _dataOther : Map[LDOther,Map[Group,Any]] =
    data.dataIncomeExcessCurve.map(IncomeExcessCurve -> _).toMap
  def dataDouble = _dataDouble
  def dataOther  = _dataOther

  /* Baseline scenario: current law */
  lazy val baseline = Baseline(
    leversOther = data.baselineIndividualIncomeTaxSchedule.map(IndividualIncomeTaxSchedule -> _).toMap
  )

  lazy val calculators = new CountryCalculators[this.type](this)

  private lazy val candidateInstruments : List[(LInstrument, Instrument)] = List(
    IndividualIncomeTax -> calculators.IndividualIncomeTaxInstrument,
  )

  private lazy val offered : Set[InputLabel] =
    parametersDouble.keySet ++ dataDouble.keySet ++ dataOther.keySet ++ baseline.leversOther.keySet

  /** The instruments whose inputs the data provide, in the order they run. */
  lazy val instruments : List[(LInstrument, Instrument)] = candidateInstruments.filter((_, i) => i.requires.subsetOf(offered))

  def instrumentsAvailable : Set[LInstrument] = instruments.map(_(0)).toSet

  lazy val mainModel = Model(
    groups           = data.groups,
    rebaser          = data.averageIncomeRebaseFactor.fold(AverageIncomeRebaser.DontRebase)(calculators.rebaser),
    parametersDouble = parametersDouble,
    dataDouble       = dataDouble,
    dataOther        = dataOther,
    baseline         = baseline,
    instruments      = instruments
  )

  /* Conveniences */

  /** A counterfactual that changes only the income tax schedule. */
  def withIndividualIncomeTaxSchedule( s : Schedule ) : Counterfactual = Counterfactual(leversOther = Map(IndividualIncomeTaxSchedule -> s))

  /** The current schedule, if the data have one. */
  def baselineIndividualIncomeTaxSchedule : Option[Schedule] = data.baselineIndividualIncomeTaxSchedule

  /** Tax as a share of total (rebased) income, over all groups and the instruments run, under the baseline or
   *  the counterfactual `results` were run against. */
  def averageTaxRate( results : Map[LInstrument,Map[Group,Instrument.Result]], reformed : Boolean ) : Double =
    val m = mainModel
    val gs = m.groups.toIndexedSeq
    val tax = gs.map: g =>
      results.valuesIterator.map(r => if reformed then r(g).reformedTaxRate else r(g).baselineTaxRate).sum * m.rebasedTotalIncome(g)
    tax.sum / gs.map(m.rebasedTotalIncome).sum

  /** The change in revenue from a counterfactual, as a share of total (rebased) income. */
  def revenueChangeShareOfIncome( counterfactual : Counterfactual ) : Double =
    val r = mainModel.run(counterfactual)
    averageTaxRate(r, reformed = true) - averageTaxRate(r, reformed = false)

  override def toString : String = s"CountryContext(${data.iso}, ${data.year})"
