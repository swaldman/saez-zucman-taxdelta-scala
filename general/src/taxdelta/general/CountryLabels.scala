package taxdelta.general

import taxdelta.model.ModelContext

/** The labels of the general (multi-country) model. A separate set from core's `SaezZucman2019Labels`, which
 *  are bespoke for the US workbook: only what the general instruments use, and named as in core where the
 *  meaning is the same. Grows as instruments are generalized (see general/TODO.md). */
abstract class CountryLabels extends ModelContext:
  // Label types the general model doesn't use yet (boolean parameters, aggregations, double and boolean
  // levers, ...) stay abstract.

  // LP means "label of parameter"
  enum LPDouble extends InputLabel:
    // Fraction of each individual's pretax income treated as income tax base (λ); see TaxdeltaData
    case IndividualIncomeTaxCalibratedBaseShareOfIncome

  // LD means "label of a (per-group) data item"
  enum LDDouble extends InputLabel:
    case EffectiveIncomeTaxShareOfIncome

  enum LDOther extends InputLabel:
    case IncomeExcessCurve // Map[Group,ExcessCurve], of pretax income, unscaled

  // LL means "label of a potential policy lever"
  enum LLOther extends InputLabel:
    case IndividualIncomeTaxSchedule

  enum LInstrument:
    case IndividualIncomeTax

  export LPDouble.*, LDDouble.*, LDOther.*, LLOther.*, LInstrument.*

  override type LabelParameterDouble  = LPDouble
  override type LabelDataDouble       = LDDouble
  override type LabelDataOther        = LDOther
  override type LabelLeverOther       = LLOther
  override type LabelInstrument       = LInstrument

  // For the string-keyed parameter overrides parsed by ModelContext's findOverrideParameters*. There are no
  // boolean or "other" parameters yet, so no names resolve to them (ModelContext treats the throw as "not found").
  protected def labelParameterBooleanFromString( labelStr : String ) : LabelParameterBoolean =
    throw new NoSuchElementException(s"No boolean parameter '$labelStr' in the general model")
  protected def labelParameterDoubleFromString ( labelStr : String ) : LabelParameterDouble  = LPDouble.valueOf(labelStr)
  protected def labelParameterOtherFromString  ( labelStr : String ) : LabelParameterOther   =
    throw new NoSuchElementException(s"No parameter '$labelStr' of other type in the general model")
