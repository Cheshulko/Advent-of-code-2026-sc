// Gauss equation solver

package cm.day07

import scala.collection.mutable

private def gcd(a: Long, b: Long): Long = if b == 0 then a else gcd(b, a % b)

case class Equation(coef: Map[String, Long], x: Long, y: Long):
  def combine(m: Long, k: Long, o: Equation): Equation =
    val c = o.coef
      .foldLeft(coef.view.mapValues(_ * m).toMap) { case (c, (v, a)) =>
        c.updated(v, c.getOrElse(v, 0L) - k * a)
      }
      .filter((_, a) => a != 0)

    val e = Equation(c, m * x - k * o.x, m * y - k * o.y)
    val g = (e.coef.values ++ Seq(e.x, e.y)).map(_.abs).reduce(gcd)

    if g <= 1 then e
    else Equation(e.coef.view.mapValues(_ / g).toMap, e.x / g, e.y / g)

class Gauss(equations: List[Equation]):
  private val solved = mutable.Map[String, Equation]()

  equations.foreach(add)

  private def add(e0: Equation): Unit =
    val e = solved.foldLeft(e0) { case (e, (v, s)) =>
      if e.coef.contains(v) then e.combine(s.coef(v), e.coef(v), s) else e
    }

    if e.coef.nonEmpty then
      val v = e.coef.head._1
      for (u, s) <- solved.toList if s.coef.contains(v) do
        solved(u) = s.combine(e.coef(v), s.coef(v), e)
      solved(v) = e

  def value(name: String): Option[(Long, Long)] =
    solved
      .get(name)
      .filter(e => e.coef.size == 1)
      .filter(e => e.x % e.coef(name) == 0 && e.y % e.coef(name) == 0)
      .map(e => (e.x / e.coef(name), e.y / e.coef(name)))
