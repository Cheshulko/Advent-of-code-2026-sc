package cm.day07

import cm.Day
import cm.Input.asLines

import scala.collection.mutable

enum Record:
  case IsAt(name: String, x: Int, y: Int)
  case IsFrom(name: String, dx: Int, dy: Int, from: String)
  case IsBetween(name: String, a: String, b: String)

  def name: String

  def deps: Seq[String] = this match
    case IsAt(_, _, _)         => Seq()
    case IsFrom(_, _, _, from) => Seq(from)
    case IsBetween(_, a, b)    => Seq(a, b)

object Day07 extends Day:
  private def parse(input: String): List[Record] =
    input.asLines.map {
      case s"$name is at $x,$y"         => Record.IsAt(name, x.toInt, y.toInt)
      case s"$name is $x,$y from $from" =>
        Record.IsFrom(name, x.toInt, y.toInt, from)
      case s"$name is between $a and $b" => Record.IsBetween(name, a, b)
    }

  private def topologicalSort(records: List[Record]): List[Record] =
    val byName = records.map(r => r.name -> r).toMap
    val seen = mutable.Set[String]()
    val tout = mutable.Map[String, Int]()
    var time = 0

    def dfs(name: String): Unit =
      if !seen(name) && byName.contains(name) then
        seen += name
        byName(name).deps.foreach(dfs)
        time += 1
        tout(name) = time

    records.foreach(r => dfs(r.name))
    records.sortBy(r => tout(r.name))

  private def coords(sorted: List[Record]): Map[String, (Int, Int)] =
    sorted.foldLeft(Map.empty[String, (Int, Int)])((pos, r) =>
      val p = r match
        case Record.IsAt(_, x, y)           => Some((x, y))
        case Record.IsFrom(_, dx, dy, from) =>
          pos.get(from).map((x, y) => (x + dx, y + dy))
        case Record.IsBetween(_, a, b) =>
          for
            (ax, ay) <- pos.get(a)
            (bx, by) <- pos.get(b)
          yield ((ax + bx) / 2, (ay + by) / 2)

      p.fold(pos)(pos.updated(r.name, _))
    )

  def part1(input: String): String =
    val (px, py) = coords(topologicalSort(parse(input))).get("SHOVEL").get
    s"$px,$py"

  def part2(input: String): String =
    def toEquations(records: List[Record]): List[Equation] =
      records.map {
        case Record.IsAt(n, x, y)        => Equation(Map(n -> 1L), x, y)
        case Record.IsFrom(n, dx, dy, f) =>
          Equation(Map(n -> 1L, f -> -1L), dx, dy)
        case Record.IsBetween(n, a, b) =>
          Equation(Map(n -> 2L, a -> -1L, b -> -1L), 0, 0)
      }

    val (px, py) = Gauss(toEquations(parse(input))).value("X").get
    s"$px,$py"
