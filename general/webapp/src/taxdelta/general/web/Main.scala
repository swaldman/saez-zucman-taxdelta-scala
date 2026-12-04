package taxdelta.general.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import taxdelta.web.Shell

/** Entry point of the general (multi-country) model's site. One page; route `#/?country=FR&plan=…`.
 *  (Links from the earlier combined site, `#/countries?country=…`, open too: only the query is read.) */
object Main:

  def main(args: Array[String]): Unit =
    val query = Var(Shell.route(dom.window.location.hash)._2)
    val app = Shell(
      title = "Income Tax Around the World",
      subtitle = "The general taxdelta model, after Saez & Zucman's taxjusticenow.org simulator: a work in progress",
      tabs = Nil,
      current = Val(""),
      page = Seq(
        // The page rewrites its own URL with replaceState, which fires no hashchange; so every hashchange is an
        // external navigation (a pasted link, back/forward): re-render.
        windowEvents(_.onHashChange) --> { _ => query.set(Shell.route(dom.window.location.hash)._2) },
        child <-- query.signal.map(CountriesPage(_))),
      footer = p("Model: the general (multi-country) taxdelta model, after Emmanuel Saez and Gabriel Zucman's taxjusticenow.org simulator. ",
        "Data: Gethin and Fisher-Post, Global Government Redistribution (income and income tax by group), WID.world (income thresholds), ",
        "and the OECD Tax Database (income tax schedules). An independent, open-source work in progress, not affiliated with these authors. ",
        "Static estimates of the income tax alone.")
    )
    renderOnDomContentLoaded(dom.document.getElementById("app"), app)
