package taxdelta.general

import taxdelta.model.{Group,Schedule}

class CountryContextTest extends munit.FunSuite:

  val Year = 2023
  lazy val all : Map[String, FixtureTaxdeltaData] = FixtureTaxdeltaData.byYear(Year)

  /** Where the reform's new top rate starts: ten times the country's average income. */
  def topThreshold( c : CountryContext ) : Double =
    val gs = c.data.groups.toIndexedSeq
    10 * gs.map(_.totalIncome).sum / gs.map(_.size.toDouble).sum

  /** A reform: a rate of at least 60% on taxable income above `topThreshold`. */
  def topRateReform( c : CountryContext ) : Schedule =
    c.baselineIndividualIncomeTaxSchedule.get.withMinimumRateAbove(topThreshold(c), 0.6)

  test("every generated country builds a model with the income tax"):
    for d <- all.values do
      val c = CountryContext(d)
      assertEquals(c.instrumentsAvailable, Set(c.IndividualIncomeTax), d.iso)
      assertEquals(c.mainModel.groups.size, 127, d.iso)

  test("baseline: the instrument gives the observed rates, and an unchanged schedule changes nothing"):
    for d <- all.values do
      val c = CountryContext(d)
      val observed = d.dataEffectiveIncomeTaxShareOfIncome.get
      val same = c.withIndividualIncomeTaxSchedule(c.baselineIndividualIncomeTaxSchedule.get.copy()) // equal, not identical
      for (label, run) <- Seq("baseline" -> c.mainModel.runBaseline(), "same schedule" -> c.mainModel.run(same)) do
        for (g, r) <- run(c.IndividualIncomeTax) do
          assertEqualsDouble(r.baselineTaxRate, observed(g), 1e-12, s"${d.iso} $label")
          assertEqualsDouble(r.reformedTaxRate, observed(g), 1e-9, s"${d.iso} $label")
      assertEqualsDouble(c.revenueChangeShareOfIncome(same), 0.0, 1e-9, d.iso)

  test("the baseline average rate is Gethin–Fisher's income tax total"):
    for d <- all.values do
      val c = CountryContext(d)
      val avg = c.averageTaxRate(c.mainModel.runBaseline(), reformed = false)
      val target = d.individualIncomeTaxTargetShareOfIncome.get
      assertEqualsDouble(avg, target, 1e-4 * math.max(target, 1e-3), d.iso)

  test("a higher top rate: rates rise only at the top, never for groups without income, and revenue rises"):
    for d <- all.values do
      val c = CountryContext(d)
      val reform = topRateReform(c)
      val cut = topThreshold(c)
      val lambda = d.paramIndividualIncomeTaxCalibratedBaseShareOfIncome.get
      val toAdult = 1.0 / d.adultShareOfPopulation.get // curves are in adults' own incomes
      val run = c.mainModel.run(c.withIndividualIncomeTaxSchedule(reform))(c.IndividualIncomeTax)
      for (g, r) <- run do
        assert(r.deltaTaxRate >= -1e-12, s"${d.iso} $g: rate fell")
        if g.averageIncome <= 0 then assertEquals(r.deltaTaxRate, 0.0, s"${d.iso} $g")
        // a group whose whole (scaled) income lies below the new bracket pays no more
        val upper = c.data.groups.toIndexedSeq.dropWhile(_ != g).drop(1).headOption.map(_.minIncome)
        if upper.exists(_ * toAdult * lambda <= cut) then
          assertEqualsDouble(r.deltaTaxRate, 0.0, 1e-12, s"${d.iso} $g: below the new bracket")
      assert(c.revenueChangeShareOfIncome(c.withIndividualIncomeTaxSchedule(reform)) > 0, d.iso)

  test("revenue change: the size-weighted change in schedule tax over total income"):
    val d = all("FR")
    val c = CountryContext(d)
    val reform = topRateReform(c)
    val lambda = d.paramIndividualIncomeTaxCalibratedBaseShareOfIncome.get
    val cur = d.baselineIndividualIncomeTaxSchedule.get
    val gs = d.groupSeq
    val direct = gs.map: g =>
      val base = ScaledExcessCurve(d.dataIncomeExcessCurve.get(g), lambda)
      g.size * (reform.averageTax(base) - cur.averageTax(base))
    .sum / gs.map(g => g.size * g.averageIncome / d.adultShareOfPopulation.get).sum
    val viaModel = c.revenueChangeShareOfIncome(c.withIndividualIncomeTaxSchedule(reform))
    assert(direct > 0)
    // equal unless the floor at zero binds somewhere, which it can't when rates only rise
    assertEqualsDouble(viaModel, direct, 1e-12)

  test("parameter overrides: by name, and unknown names are refused"):
    val d = all("US")
    val half = CountryContext(d, Map("IndividualIncomeTaxCalibratedBaseShareOfIncome" -> 0.5))
    assertEquals(half.mainModel.parametersDouble(half.IndividualIncomeTaxCalibratedBaseShareOfIncome), 0.5)
    val asInt = CountryContext(d, Map("IndividualIncomeTaxCalibratedBaseShareOfIncome" -> 1))
    assertEquals(asInt.mainModel.parametersDouble(asInt.IndividualIncomeTaxCalibratedBaseShareOfIncome), 1.0)
    intercept[IllegalArgumentException](CountryContext(d, Map("NoSuchParameter" -> 0.5)))
    intercept[IllegalArgumentException](CountryContext(d, Map("IndividualIncomeTaxCalibratedBaseShareOfIncome" -> "half")))

  test("data without an income tax schedule give a model with no instruments"):
    val d = all("US")
    val bare = new TaxdeltaData:
      def countryName = d.countryName
      def iso         = "XX"
      def year        = d.year
      def groups      = d.groups
      def yearUsdPPP  = d.yearUsdPPP
      def defl        = d.defl
      def xppp_us     = d.xppp_us
      def quality     = d.quality
      def paramIndividualIncomeTaxCalibratedBaseShareOfIncome = None
      def baselineIndividualIncomeTaxSchedule = None
      def dataEffectiveIncomeTaxShareOfIncome = d.dataEffectiveIncomeTaxShareOfIncome
      def dataIncomeExcessCurve : Option[Map[Group, taxdelta.model.ExcessCurve]] = d.dataIncomeExcessCurve
    val c = CountryContext(bare)
    assertEquals(c.instrumentsAvailable, Set.empty)
    assertEquals(c.mainModel.runBaseline(), Map.empty)
