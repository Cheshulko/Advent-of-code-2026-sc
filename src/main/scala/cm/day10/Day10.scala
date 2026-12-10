package cm.day10

import cm.Day
import cm.Input.asLines

import scala.collection.immutable.Queue
import scala.collection.mutable

object Day10 extends Day:
  enum Tile:
    case Path
    case Crystal
    case Robot
    case Shelter

  object Tile:
    def parse(c: Char): Tile = c match
      case '.' => Path
      case '#' => Crystal
      case '@' => Robot
      case 'S' => Shelter

  case class Point(i: Int, j: Int, tile: Tile)

  private type Grid = Vector[Vector[Point]]

  private val Dirs = List((-1, 0), (1, 0), (0, -1), (0, 1))

  private def parseGrid(block: String): Grid =
    block.asLines.iterator.zipWithIndex.map { (line, i) =>
      line.iterator.zipWithIndex
        .map((c, j) => Point(i, j, Tile.parse(c)))
        .toVector
    }.toVector

  private def parse(input: String): List[Grid] =
    input.split("\n\n").iterator.map(parseGrid).toList

  private def collect(grid: Grid, tile: Tile): Vector[Point] =
    grid.flatten.filter(_.tile == tile)

  private def move(grid: Grid, p: Point, di: Int, dj: Int): Point =
    grid
      .lift(p.i + di)
      .flatMap(_.lift(p.j + dj))
      .filter(_.tile != Tile.Crystal)
      .getOrElse(p)

  private def bfs(grid: Grid, starts: Seq[Point]): Vector[Vector[Int]] =
    def go(
        queue: Queue[Point],
        dist: Vector[Vector[Int]]
    ): Vector[Vector[Int]] =
      queue.dequeueOption match
        case None            => dist
        case Some((p, rest)) =>
          val next = Dirs
            .map((di, dj) => move(grid, p, di, dj))
            .filter(q => dist(q.i)(q.j) == -1)
          val updated = next.foldLeft(dist) { (d, q) =>
            d.updated(q.i, d(q.i).updated(q.j, dist(p.i)(p.j) + 1))
          }

          go(rest.enqueueAll(next), updated)

    val dist = starts.foldLeft(Vector.fill(grid.size, grid.head.size)(-1)) {
      (d, s) => d.updated(s.i, d(s.i).updated(s.j, 0))
    }

    go(Queue.from(starts), dist)

  private def solveRegion(grid: Grid): Long =
    val robots = collect(grid, Tile.Robot)
    val shelters = collect(grid, Tile.Shelter)

    val cost = robots.map { r =>
      val dist = bfs(grid, List(r))
      shelters.map(s => dist(s.i)(s.j))
    }

    val n = robots.size
    val m = shelters.size
    val Inf = Long.MaxValue
    val dp = Array.fill(n + 1, 1 << m)(Inf)
    dp(0)(0) = 0

    for
      i <- 0 until n
      mask <- 0 until (1 << m)
      if dp(i)(mask) != Inf
      s <- 0 until m
      if (mask & (1 << s)) == 0 && cost(i)(s) >= 0
    do
      val next = mask | (1 << s)
      dp(i + 1)(next) = dp(i + 1)(next) min (dp(i)(mask) + cost(i)(s))

    dp(n).min

  def part1(input: String): Long =
    parse(input).map(solveRegion).product

  private def AStar(grid: Grid): Long =
    val distToShelter = bfs(grid, collect(grid, Tile.Shelter))

    def h(state: Vector[Point]): Int =
      state.iterator.map(p => distToShelter(p.i)(p.j)).max

    val start = collect(grid, Tile.Robot)
    val best = mutable.HashMap(start -> 0)
    val byF: Ordering[(Int, Int, Vector[Point])] = Ordering.by(-_._1)
    val open = mutable.PriorityQueue.empty(using byF)
    open.enqueue((h(start), 0, start))

    var answer = -1L
    while answer < 0 && open.nonEmpty do
      val (_, g, state) = open.dequeue()
      if g == best(state) then
        if h(state) == 0 then answer = g
        else
          for (di, dj) <- Dirs do
            val next = state.map(move(grid, _, di, dj))
            if best.get(next).forall(g + 1 < _) then
              best(next) = g + 1
              open.enqueue((g + 1 + h(next), g + 1, next))

    answer

  def part2(input: String): Long =
    parse(input).map(AStar).product
