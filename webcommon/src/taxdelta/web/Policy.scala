package taxdelta.web

import taxdelta.model.Schedule

import scala.scalajs.js

/** The UI's own description of a plan: one value per lever, keyed by a stable id. Each app defines its levers'
 *  ids and translates a [[Policy]] into its model's counterfactuals. */
enum LeverValue:
  case Num(x: Double)
  case Flag(b: Boolean)
  case Sched(s: Schedule)

final case class Policy(values: Map[String, LeverValue]):
  def ++(o: Policy): Policy = Policy(values ++ o.values)
  def set(id: String, v: Double): Policy = Policy(values.updated(id, LeverValue.Num(v)))
  def set(id: String, v: Boolean): Policy = Policy(values.updated(id, LeverValue.Flag(v)))
  def set(id: String, v: Schedule): Policy = Policy(values.updated(id, LeverValue.Sched(v)))
  def get(id: String): Option[LeverValue] = values.get(id)
  def num(id: String): Double = values(id) match
    case LeverValue.Num(x) => x
    case v                 => throw new IllegalArgumentException(s"lever '$id' is not a number: $v")
  def flag(id: String): Boolean = values(id) match
    case LeverValue.Flag(b) => b
    case v                  => throw new IllegalArgumentException(s"lever '$id' is not a flag: $v")
  def schedule(id: String): Schedule = values(id) match
    case LeverValue.Sched(s) => s
    case v                   => throw new IllegalArgumentException(s"lever '$id' is not a schedule: $v")

object Policy:
  val empty: Policy = Policy(Map.empty)

enum LeverKind:
  case Slider(min: Double, max: Double, step: Double, percent: Boolean = true)
  case Toggle
  case Brackets(maxRate: Double)

final case class LeverSpec(id: String, label: String, section: String, kind: LeverKind, help: String = "")

/** Compact JSON for policies, as in the original site's links:
 *  `{"vat.rate":0.05,"ftt.enabled":true,"pit.schedule":{"thresholds":[0,77000],"rates":[0.12,0.22]}}`. */
object PolicyJson:

  def write(p: Policy): String =
    val o = js.Dictionary.empty[js.Any]
    for (k, v) <- p.values.toSeq.sortBy(_._1) do
      o(k) = v match
        case LeverValue.Num(x)   => x
        case LeverValue.Flag(b)  => b
        case LeverValue.Sched(s) => js.Dictionary[js.Any]("thresholds" -> js.Array(s.thresholds*), "rates" -> js.Array(s.rates*))
    js.JSON.stringify(o)

  /** Parses a policy, skipping (rather than failing on) entries that aren't well formed. */
  def read(s: String): Policy =
    val o = js.JSON.parse(s).asInstanceOf[js.Dictionary[js.Any]]
    def nums(a: js.Any): Option[IndexedSeq[Double]] =
      if js.Array.isArray(a) then
        val arr = a.asInstanceOf[js.Array[js.Any]]
        Option.when(arr.forall(x => js.typeOf(x) == "number"))(arr.map(_.asInstanceOf[Double]).toIndexedSeq)
      else None
    val entries = o.toSeq.flatMap { (k, v) =>
      js.typeOf(v) match
        case "number"  => Some(k -> LeverValue.Num(v.asInstanceOf[Double]))
        case "boolean" => Some(k -> LeverValue.Flag(v.asInstanceOf[Boolean]))
        case "object" if v != null =>
          val d = v.asInstanceOf[js.Dictionary[js.Any]]
          for
            ts <- d.get("thresholds").flatMap(nums)
            rs <- d.get("rates").flatMap(nums)
            if ts.nonEmpty && ts.length == rs.length
          yield k -> LeverValue.Sched(Controls.normalize(ts, rs))
        case _ => None
    }
    Policy(entries.toMap)
