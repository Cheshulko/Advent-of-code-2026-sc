package cm.day06

import cm.Day
import cm.Input.asLines

object Day06 extends Day:
  private def graph(input: String): Map[Int, Vector[Int]] =
    input.asLines.toVector
      .flatMap { case s"$from-$tos" =>
        tos
          .split(',')
          .map(_.toInt)
          .flatMap(to => Seq(from.toInt -> to, to -> from.toInt))
      }
      .groupMap(_._1)(_._2)

  def part1(input: String): Int =
    def solve(adj: Map[Int, Vector[Int]]): Int =
      val o1 = adj.filter((_, v) => v.length == 3 || v.length == 2)
      val o2 = adj.filter((_, v) => v.length == 1)
      val out = if o1.isEmpty then o2 else o1

      if out.isEmpty then adj.keys.head
      else
        val rest = adj.collect {
          case (k, v) if !out.contains(k) => k -> v.filterNot(out.contains)
        }

        solve(rest)

    solve(graph(input))

  private def bfs(adj: Map[Int, Vector[Int]], start: Int): Map[Int, Int] =
    def go(front: Set[Int], d: Int, seen: Map[Int, Int]): Map[Int, Int] =
      val next = front.flatMap(adj).filterNot(seen.contains)
      if next.isEmpty then seen
      else go(next, d + 1, seen ++ next.map(_ -> (d + 1)))

    go(Set(start), 0, Map(start -> 0))

  private val orientations = Seq[((Int, Int)) => (Int, Int)](
    (r, c) => (r, c),
    (r, c) => (r, -c),
    (r, c) => (-r, c),
    (r, c) => (-r, -c),
    (r, c) => (c, r),
    (r, c) => (c, -r),
    (r, c) => (-c, r),
    (r, c) => (-c, -r)
  )

  def part2(input: String): String =
    val adj = graph(input)

    val corners = adj.filter((_, v) => v.length == 2).keys.toSeq
    val a = corners.head
    val da = bfs(adj, a)
    val b = corners.filter(_ != a).minBy(da)
    val db = bfs(adj, b)
    val w = da(b)

    /*
      (0,0)       (0,w)
        a ---(w)--- b
        . . . . . . .
        . x . . . . .
        . . . . . . .
     */

    def pos(v: Int): (Int, Int) =
      ((da(v) + db(v) - w) / 2, (da(v) - db(v) + w) / 2)

    def coord(turn: ((Int, Int)) => (Int, Int), v: Int): (Int, Int) =
      val (r, c) = turn(pos(v))
      val (r1, c1) = turn(pos(1))
      (47 + r - r1, 30 + c - c1)

    val turn = orientations
      .find(t => coord(t, 2) == (29, 59) && coord(t, 3) == (56, 35))
      .get

    val (x, y) = coord(turn, 2026)
    s"$x,$y"
