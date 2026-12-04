package taxdelta.web

/** The Saez–Zucman simulator's lever ids and the controls generated for them.
 *
 *  The ids (and the JSON in shared links) are those of the original saez-zucman-taxsim-scala site, so its
 *  links open here too. [[Sim]] translates a [[Policy]] into a `Counterfactual` of the model's context. */
object Levers:
  val nitRate            = "nit.rate"
  val vatRate            = "vat.rate"
  val salesReduction     = "sales.reduction"
  val healthReduction    = "health.reduction"
  val healthHeadTax      = "health.headTax"
  val wealthEvasion      = "wealth.evasion"
  val wealthSchedule     = "wealth.schedule"
  val ftt                = "ftt.enabled"
  val estateAvoidance    = "estate.avoidance"
  val estateTopRate      = "estate.topRate"
  val corpRate           = "corp.rate"
  val corpMultinationals = "corp.multinationals"
  val pitCapitalGains    = "pit.capitalGainsFull"
  val pitDividends       = "pit.dividendsFull"
  val pitIntegration     = "pit.integration"
  val pitSchedule        = "pit.schedule"
  val healthAsTax        = "options.healthAsTax"

  val OptionsSection = "Options"

  import LeverKind.*
  val schema: IndexedSeq[LeverSpec] = IndexedSeq(
    LeverSpec(nitRate, "National income tax rate", "Broad taxes", Slider(0, 0.2, 0.005)),
    LeverSpec(vatRate, "Value added tax rate", "Broad taxes", Slider(0, 0.2, 0.005)),
    LeverSpec(salesReduction, "Sales and excise tax reduction", "Broad taxes", Slider(0, 1, 0.05),
      "0% = current; 50% ≈ eliminating sales taxes only"),
    LeverSpec(healthReduction, "Private health insurance replaced by public funding", "Broad taxes", Slider(0, 1, 0.05)),
    LeverSpec(healthHeadTax, "Employer head tax equal to employers' health contributions", "Broad taxes", Toggle),
    LeverSpec(wealthEvasion, "Wealth tax evasion rate", "Wealth tax", Slider(0, 1, 0.05)),
    LeverSpec(wealthSchedule, "Wealth tax brackets", "Wealth tax", Brackets(0.1)),
    LeverSpec(ftt, "0.1% financial transaction tax", "Wealth tax", Toggle,
      "Modeled as a wealth tax of 0.05% below $1m and 0.1% above"),
    LeverSpec(estateAvoidance, "Estate tax avoidance rate", "Estate tax", Slider(0, 1, 0.05)),
    LeverSpec(estateTopRate, "Estate tax top marginal rate", "Estate tax", Slider(0, 1, 0.01)),
    LeverSpec(corpRate, "Effective corporate tax rate on US profits", "Corporate tax", Slider(0, 1, 0.01)),
    LeverSpec(corpMultinationals, "Better taxation of multinationals", "Corporate tax", Toggle),
    LeverSpec(pitCapitalGains, "Capital gains taxed as ordinary income", "Individual income tax", Toggle),
    LeverSpec(pitDividends, "Dividends taxed as ordinary income", "Individual income tax", Toggle),
    LeverSpec(pitIntegration, "Integrate dividend and corporate taxes", "Individual income tax", Toggle),
    LeverSpec(pitSchedule, "Income tax brackets", "Individual income tax", Brackets(1.0)),
    LeverSpec(healthAsTax, "Show private health insurance as a tax", OptionsSection, Toggle)
  )
  val byId: Map[String, LeverSpec] = schema.map(s => s.id -> s).toMap

