package taxdelta.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

/** The frame both apps share: a top bar (brand, optional tabs, color-theme button), the page, and a footer. */
object Shell:

  /** A tab: its route key, its label. */
  final case class Tab(key: String, label: String)

  /** Splits a location hash (`#/path?query`) into its path and query. */
  def route(hash: String): (String, String) =
    val h = hash.stripPrefix("#").stripPrefix("/")
    h.indexOf('?') match
      case -1 => (h, "")
      case i  => (h.take(i), h.drop(i + 1))

  /** @param current the current page's route key, to highlight its tab */
  def apply(title: String, subtitle: String, tabs: Seq[Tab], current: Signal[String], page: Modifier[HtmlElement],
            footer: Modifier[HtmlElement]): HtmlElement =
    val theme = Var(scala.util.Try(Option(dom.window.localStorage.getItem("theme")).getOrElse("auto")).getOrElse("auto"))

    def applyTheme(t: String): Unit =
      val root = dom.document.documentElement
      if t == "auto" then root.removeAttribute("data-theme") else root.setAttribute("data-theme", t)
      scala.util.Try(dom.window.localStorage.setItem("theme", t))

    def tab(t: Tab) =
      a(cls <-- current.map(k => if k == t.key then "tab active" else "tab"), href := s"#/${t.key}", t.label)

    div(
      theme.signal --> applyTheme,
      div(cls := "topbar",
        div(cls := "topbar-inner",
          div(cls := "brand",
            span(cls := "h1", styleAttr := "font-weight:650", title),
            span(cls := "sub", subtitle)),
          if tabs.isEmpty then emptyNode else navTag(cls := "tabs", tabs.map(tab)),
          button(cls := "theme-btn", aria.label := "Color theme",
            child.text <-- theme.signal.map {
              case "light" => "Light"
              case "dark"  => "Dark"
              case _       => "Auto"
            },
            onClick --> { _ =>
              theme.update {
                case "auto"  => "light"
                case "light" => "dark"
                case _       => "auto"
              }
            })
        )
      ),
      page,
      div(cls := "footer", footer)
    )

/** Explanatory text shared by both apps. */
object Notes:
  /** What "pretax (national) income" means: broader than any tax base. */
  val broadIncomeDefinition: String =
    "It is broad: all of national income before taxes and transfers, including income no tax return shows, " +
    "such as retained corporate profits, employer social contributions and the imputed rent of owner-occupied homes; " +
    "pensions count when received. "
