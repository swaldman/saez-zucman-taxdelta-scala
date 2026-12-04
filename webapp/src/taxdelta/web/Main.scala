package taxdelta.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

/** Entry point of the Saez–Zucman simulator. Routes: `#/figures` (default) and `#/simulator[?plan=…]`. */
object Main:

  private def route(hash: String): (String, String) =
    val (path, query) = Shell.route(hash)
    (if path == "simulator" then path else "figures", query)

  def main(args: Array[String]): Unit =
    val page = Var(route(dom.window.location.hash))
    val app = Shell(
      title = "Tax Justice Simulator",
      subtitle = "An open, live reimplementation of Saez & Zucman's taxjusticenow.org model (taxdelta engine)",
      tabs = Seq(Shell.Tab("figures", "The 2020 plans"), Shell.Tab("simulator", "Build your own")),
      current = page.signal.map(_._1),
      page = Seq(
        // The simulator rewrites its own URL with replaceState, which fires no hashchange; so every
        // hashchange is an external navigation (a tab click, a pasted link, back/forward): re-render.
        windowEvents(_.onHashChange) --> { _ => page.set(route(dom.window.location.hash)) },
        child <-- page.signal.map {
          case ("simulator", query) => SimulatorPage(query)
          case _                    => FiguresPage()
        }),
      footer = p("Model and data: Emmanuel Saez and Gabriel Zucman, ",
        i("The Triumph of Injustice"), " (2019) and the taxjusticenow.org simulator (January 2020 version), ",
        "for 2018 US incomes and taxes. This is an independent, open-source reimplementation, running on the reworked taxdelta model, and is not affiliated with the authors. ",
        "Static estimates unless noted; new public spending is not modeled.")
    )
    renderOnDomContentLoaded(dom.document.getElementById("app"), app)
