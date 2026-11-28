package taxdelta.model

import scala.util.control.NonFatal

abstract class SaezZucman2019Labels extends ModelContext:
  // LP means "label of parameter"
  enum LPBoolean extends InputLabel:
    case CountPrivateHealthPremiumsAsTax
    case ReplicateWorkbookForeignDoubleCount

  // Note: LongRun- prefixed params are to the experimental behavioral model
  enum LPDouble extends InputLabel:
    case AverageSalesTaxShareOfIncome
    case AverageValueAddedTaxableConsumptionShareOfIncome
    case CloselyHeldCorpTotalRetainedEarnings
    case ConsumerIncidenceShare
    case CorporateTaxCurrentDomesticProfits
    case CorporateTaxCurrentDomesticReceipts
    case CorporateTaxCurrentForeignReceipts
    case CorporateTaxCurrentStateReceipts
    case CorporateTaxForeignReceiptsUnderStrongerEnforcement
    case EmployerShareOfPrivateHealthPremiums
    case EstateTaxCurrentAvoidanceRate
    case EstateTaxCurrentStatutoryTopRate
    case FiscalCapitalGainsTaxableShare // income stats exclude realized gains, but the tax base does in part include them
    case LongRunAveragePreTaxIncomeGrowth
    case LongRunBargainingElasticity
    case LongRunIncentiveElasticity
    case LongRunImpliedMarginalTaxRateCap
    case LongRunMarginalTaxRateSmoothingHalfWindow
    case LongRunMarginalTaxRateSmoothingPasses

  enum LPOther extends InputLabel:
    case LongRunBargainingWeightFunction // a function Group => Double

  // LD means "label of a (per-group) data item"
  enum LDDouble extends InputLabel:
    case AvgOrdinaryMarginalTaxRate
    case AvgPortionOfOrdinaryMarginalTaxRateAboveTwentyPercent
    case CorporateTaxShareOfIncome
    case EffectiveIncomeTaxShareOfIncome
    case EmployersHealthInsuranceContributionShareOfIncome
    case EstateTaxShareOfIncome
    case PayrollTaxShareOfIncome
    case PropertyTaxShareOfIncome
    case SalesTaxShareOfIncome
    case NationalIncomeTaxBase
    case NumberOfAdults
    case FiscalCapitalGains
    case FiscalDividends
    case FiscalIncomeIncludingCapitalGains
    case LongRunPretaxIncome1980
    case LongRunPretaxIncome2018 // basically the same as denom, or our rebased agi, but there are some small differences, so we use this to reproduce the worksheet

  enum LDOther extends InputLabel:
    case IncomeExcessCurve
    case WealthExcessCurve

  // LA means "label of an aggregation precomputed from the data"
  enum LADouble extends InputLabel:
    case TotalGainsAndDividends

  // LL means "label of a potential policy lever"
  enum LLBoolean extends InputLabel:
    case CloselyHeldCorpTaxRetainedEarningsAtOrdinaryRates
    case CorporateTaxDeployStrongerEnforcement
    case EmployerSponsoredHealthPremiumsBecomeHeadTaxAsPayrollTax
    case IndividualIncomeTaxCapitalGainsTaxedAtOrdinaryRate
    case IndividualIncomeTaxDividendsTaxedAtOrdinaryRate
    case IndividualIncomeTaxIntegratedTaxOnDividendedProfitsAtOrdinaryRate

  enum LLDouble extends InputLabel:
    case CorporateTaxProposedEffectiveRate
    case EstateTaxAnticipatedAvoidanceRate
    case EstateTaxProposedTopRate
    case NationalIncomeTaxRate // a flat tax
    case ValueAddedTaxRate
    case ReductionOfEmployerSponsoredPrivateHealthPremiums
    case SalesAndExciseTaxReduction // existing tax rescaled by (1 - SalesAndExciseTaxReduction)
    case WealthTaxEvasionRate

  enum LLOther extends InputLabel:
    case IndividualIncomeTaxSchedule
    case WealthTaxSchedule

  enum LInstrument:
    case CorporateTax
    case EstateTax
    case HealthInsuranceTax
    case IndividualIncomeTax
    case NationalIncomeTax
    case PayrollTax
    case PropertyTax
    case SalesAndExciseTax
    case ValueAddedTax
    case WealthTax

  export LPBoolean.*, LPDouble.*, LPOther.*, LDDouble.*, LDOther.*, LADouble.*, LLBoolean.*, LLDouble.*, LLOther.*, LInstrument.*

  override type LabelParameterBoolean  = LPBoolean
  override type LabelParameterDouble   = LPDouble
  override type LabelParameterOther    = LPOther
  override type LabelDataDouble        = LDDouble
  override type LabelDataOther         = LDOther
  override type LabelAggregationDouble = LADouble
  override type LabelLeverBoolean      = LLBoolean
  override type LabelLeverDouble       = LLDouble
  override type LabelLeverOther        = LLOther
  override type LabelInstrument        = LInstrument

  protected def labelParameterBooleanFromString( labelStr : String ) : LabelParameterBoolean = LPBoolean.valueOf(labelStr)
  protected def labelParameterDoubleFromString ( labelStr : String ) : LabelParameterDouble  = LPDouble.valueOf(labelStr)
  protected def labelParameterOtherFromString  ( labelStr : String ) : LabelParameterOther   = LPOther.valueOf(labelStr)


