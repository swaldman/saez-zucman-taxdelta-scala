package taxdelta.general.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import taxdelta.web.*

import scala.scalajs.js.URIUtils

/** The general (multi-country) model: pick a country, edit its income tax schedule, and see the income tax rate
 *  of every income group and the revenue raised. Route: `#/?country=FR&plan=…`, where `plan` is the JSON of the
 *  levers that differ from the country's current law. */
object CountriesPage:

  final case class State(iso: String, policy: Policy)

  private def params(query: String): Map[String, String] =
    query.split("&").filter(_.contains("=")).map { kv =>
      val Array(k, v) = kv.split("=", 2)
      k -> URIUtils.decodeURIComponent(v)
    }.toMap

  def parseQuery(query: String): State =
    val ps = params(query)
    val sim = ps.get("country").flatMap(CountrySim(_)).getOrElse(CountrySim(CountrySim.DefaultIso).get)
    val changes = ps.get("plan").flatMap(s => scala.util.Try(PolicyJson.read(s)).toOption).getOrElse(Policy.empty)
    val valid = changes.values.filter((k, v) => k == CountrySim.PitSchedule && v.isInstanceOf[LeverValue.Sched])
    State(sim.iso, sim.current ++ Policy(valid))

  def query(s: State): String =
    val cur = CountrySim(s.iso).get.current
    val diff = Policy(s.policy.values.filter((k, v) => !cur.get(k).contains(v)))
    s"?country=${s.iso}" + (if diff.values.isEmpty then "" else "&plan=" + URIUtils.encodeURIComponent(PolicyJson.write(diff)))

  /** Whom the general model covers, and how its groups are formed. */
  def populationNote: HtmlElement =
    p(cls := "muted small",
      "Adults (20 and over), ranked by pretax national income, with no one excluded for low income; incomes of couples split equally ",
      "(WID's equal-split series, as used by Gethin and Fisher-Post). Income groups are percentiles, with finer groups ",
      "within the top 1%, up to the top 0.001%; there is no separate top-400 group. ",
      "Pretax national income is the measure of income throughout. ", Notes.broadIncomeDefinition,
      "Tax rates are shares of it. Bracket thresholds are the law's, and apply to taxable income, which is much narrower: ",
      "the note under the brackets says what an adult's pretax national income must be for each to apply. ",
      "This is a different model from Saez and Zucman's US simulator (taxjusticenow.org), with different data, population and ",
      "assumptions, so its rates are not comparable with that simulator's.")

  private val bottom50: GroupInfo => Boolean = _.percentile < 50
  private val middle40: GroupInfo => Boolean = g => g.percentile >= 50 && g.percentile < 90
  private val top10: GroupInfo => Boolean = _.percentile >= 90 - 1e-9
  private val top1: GroupInfo => Boolean = _.percentile >= 99 - 1e-9
  private val top01: GroupInfo => Boolean = _.percentile >= 99.9 - 1e-9

  private val scheduleSpec = LeverSpec(CountrySim.PitSchedule, "Income tax brackets", "Individual income tax", LeverKind.Brackets(1.0))

  def apply(initialQuery: String): HtmlElement =
    val init = parseQuery(initialQuery)
    val iso = Var(init.iso)
    val policy = Var(init.policy)
    val sims: Signal[CountrySim] = iso.signal.map(CountrySim(_).get)

    def countrySelect = select(aria.label := "Country", idAttr := "country-select",
      CountrySim.countries.map((code, name) => option(value := code, name)),
      controlled(
        value <-- iso.signal,
        onChange.mapToValue --> { code =>
          CountrySim(code).foreach { s => policy.set(s.current); iso.set(code) }
        }))

    def body(sim: CountrySim): HtmlElement =
      val current = sim.current
      val outcome: Signal[CountryOutcome] = policy.signal.map(sim.run)
      val copied = Var(false)

      val panel = div(cls := "card panel",
        div(cls := "panel-actions",
          select(aria.label := "Start from a plan",
            option(value := "", "Load a plan…"),
            sim.presets.map((k, l, _) => option(value := k, l)),
            onChange.mapToValue --> { k => sim.presets.find(_._1 == k).foreach((_, _, p) => policy.set(current ++ p)) },
            value <-- policy.signal.map(_ => "")
          ),
          button(cls := "btn", "Reset", onClick --> { _ => policy.set(current) }),
          button(cls := "btn primary", "Copy link", onClick --> { _ =>
            dom.window.navigator.clipboard.writeText(dom.window.location.href)
            copied.set(true)
            dom.window.setTimeout(() => copied.set(false), 1800)
          }),
          child <-- copied.signal.map(c => if c then span(cls := "toast", "Link copied") else emptyNode)
        ),
        fieldSet(cls := "section", legend("Individual income tax"),
          Controls.brackets(scheduleSpec, LeverKind.Brackets(1.0), policy.signal.map(_.schedule(CountrySim.PitSchedule)),
            current.schedule(CountrySim.PitSchedule), v => policy.update(_.set(CountrySim.PitSchedule, v)), sim.currency),
          div(cls := "help", idAttr := "base-share-help",
            s"Thresholds are the law's, in ${sim.name}'s currency at ${sim.year} prices, and apply to taxable income. ",
            if sim.perAdult then
              s"The model takes an adult's taxable income to be ${Format.pct(sim.baseShare, 0)} of their own pretax national income: "
            else
              s"The model takes taxable income to be ${Format.pct(sim.baseShare, 0)} of pretax national income: ",
            "the share at which the current schedule reproduces the income tax actually collected. ",
            "It stands in for everything between the two: income that is never taxable (retained corporate profits, ",
            "employer contributions, imputed rent), income taxed separately or at lower rates, allowances, deductions, credits and evasion.",
            (for t <- sim.currentSchedule.thresholds.find(_ > 0) if sim.perAdult yield
              s" So the ${Format.amount(t, sim.currency)} threshold applies from a pretax national income of about " +
              s"${Format.amount(t / sim.baseShare, sim.currency)}.").getOrElse("")))
      )

      val totals = outcome.map(o => Seq(
        Series("Current law", "series-1", o.baseline),
        Series("Your plan", "series-2", o.proposed, emph = true)))
      val change = outcome.map(o => Seq(Series("Change", "series-2", o.delta)))

      def stat(label: String, value: Signal[String], delta: Signal[String] = Val(""), hero: Boolean = false) =
        div(cls := (if hero then "stat hero" else "stat"),
          div(cls := "label", label), div(cls := "value", child.text <-- value), div(cls := "delta", child.text <-- delta))
      def rateStat(label: String, which: GroupInfo => Boolean) =
        stat(label, outcome.map(o => Format.pct(o.proposedRate(which))),
          outcome.map(o => s"Current law: ${Format.pct(o.baselineRate(which))}"))

      val noIncome = sim.groups.count(_.income <= 0)
      val notes = sim.data.notes.filter(n => n.topic.startsWith("income-tax") || n.topic == "currency" || n.topic == "groups" || n.topic == "quality")

      val results = div(
        div(cls := "stats",
          stat("Net new revenue, % of national income", outcome.map(o => Format.signedPct(o.revenueShareOfIncome)), Val("relative to current law"), hero = true),
          stat(s"Per year (${sim.year} prices)", outcome.map(o => Format.bn(o.annualRevenue, signed = true, sym = sim.currency)),
            outcome.map(o => s"Income tax now: ${Format.pct(o.baselineAverageRate, 1)} of income")),
          rateStat("Bottom 50%", bottom50),
          rateStat("Middle 40%", middle40),
          rateStat("Top 10%", top10),
          rateStat("Top 1%", top1),
          rateStat("Top 0.1%", top01)
        ),
        div(cls := "card",
          div(cls := "card-head", div(cls := "titles",
            h2(s"Income tax rate by income group: ${sim.name}"),
            p("Individual income tax as a share of pretax national income: current law vs your plan. Hover or use ←/→ for details.",
              if noIncome > 0 then s" The bottom $noIncome groups have no income in the data, so have no rate." else ""))),
          Charts.legend(totals),
          Charts.lineChart(sim.xs, totals, sim.ticks, sim.labels, sim.groupSub, ariaLabel = s"Income tax rate by income group in ${sim.name}, current law vs your plan"),
          Charts.dataTable(sim.labels, totals)
        ),
        div(cls := "card",
          div(cls := "card-head", div(cls := "titles", h2("Change in tax rate"), p("Your plan minus current law, in percentage points of pretax national income."))),
          Charts.lineChart(sim.xs, change, sim.ticks, sim.labels, sim.groupSub, height = 220,
            yFormat = Format.pct(_, 1), tipFormat = Format.signedPct(_, 2), ariaLabel = "Change in income tax rate by income group"),
          Charts.dataTable(sim.labels, change, fmt = Format.signedPct(_, 2))
        ),
        div(cls := "card",
          div(cls := "card-head", div(cls := "titles", h2("About these data"),
            p(s"Data quality: ${sim.data.quality}. Income tax only, for now: other taxes are not yet in the general model, ",
              "and there are no behavioral responses."))),
          detailsTag(cls := "data", summaryTag(s"How ${sim.name}'s figures were built (${notes.size} notes)"),
            ul(notes.map(n => li(n.text))))
        )
      )
      div(cls := "sim", panel, results)

    div(cls := "page",
      iso.signal.combineWith(policy.signal).map(State.apply) --> { s =>
        dom.window.history.replaceState(null, "", "#/" + query(s))
      },
      div(cls := "lede",
        h1("Income tax around the world"),
        p(cls := "secondary",
          s"The general model, with data for ${CountrySim.countries.size} countries (${CountrySim.Year}): ",
          "rates by income group from Gethin & Fisher-Post's Global Government Redistribution data, schedules from the OECD Tax Database. ",
          "Pick a country, change its income tax brackets, and see who pays more."),
        populationNote,
        div(cls := "panel-actions", label(forId := "country-select", "Country "), countrySelect)
      ),
      child <-- sims.map(body)
    )
