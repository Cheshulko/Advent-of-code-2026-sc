package cm.day09

import cm.Day
import cm.Input.asLines

import scala.collection.immutable.Queue

object Day09 extends Day:
  private type Grid = Vector[Vector[Point]]

  enum Dir(val di: Int, val dj: Int):
    case Up extends Dir(-1, 0)
    case Down extends Dir(1, 0)
    case Left extends Dir(0, -1)
    case Right extends Dir(0, 1)

    def opposite: Dir = this match
      case Up    => Down
      case Down  => Up
      case Left  => Right
      case Right => Left

  enum Shape(val ch: Char, val dirs: Set[Dir], val printTime: Int):
    case Vertical extends Shape('|', Set(Dir.Up, Dir.Down), 2)
    case Horizontal extends Shape('-', Set(Dir.Left, Dir.Right), 3)
    case DownRight extends Shape('F', Set(Dir.Down, Dir.Right), 5)
    case DownLeft extends Shape('7', Set(Dir.Down, Dir.Left), 7)
    case UpRight extends Shape('L', Set(Dir.Up, Dir.Right), 11)
    case UpLeft extends Shape('J', Set(Dir.Up, Dir.Left), 13)

  object Shape:
    private val byChar: Map[Char, Shape] = values.map(s => s.ch -> s).toMap

    def fromChar(c: Char): Option[Shape] = byChar.get(c)

  enum Point:
    case Obstruction
    case Damaged
    case Trace(shape: Shape)

  object Point:
    def parse(c: Char): Point = c match
      case '#'   => Obstruction
      case '.'   => Damaged
      case other =>
        Shape
          .fromChar(other)
          .map(Trace(_))
          .get

  private def isShapeFit(
      grid: Grid,
      i: Int,
      j: Int,
      shape: Shape
  ): Boolean =
    def neighbor(d: Dir): Option[Point] =
      grid.lift(i + d.di).flatMap(_.lift(j + d.dj))

    Dir.values.forall { d =>
      (shape.dirs.contains(d), neighbor(d)) match
        case (true, None)                     => false
        case (true, Some(Point.Obstruction))  => false
        case (true, Some(Point.Trace(other))) =>
          other.dirs.contains(d.opposite)
        case (true, Some(Point.Damaged)) => true

        case (false, Some(Point.Trace(other))) =>
          !other.dirs.contains(d.opposite)
        case (false, _) => true
    }

  private def onlyShapeFit(
      grid: Grid,
      i: Int,
      j: Int
  ): Option[Shape] = grid(i)(j) match
    case Point.Obstruction  => None
    case Point.Trace(shape) => Some(shape)
    case Point.Damaged      =>
      Shape.values.filter(isShapeFit(grid, i, j, _)) match
        case Array(only) => Some(only)
        case _           => None

  private def isDamaged(grid: Grid, i: Int, j: Int): Boolean =
    grid.lift(i).flatMap(_.lift(j)).contains(Point.Damaged)

  private def bfs(grid: Grid): Grid =
    def go(queue: Queue[(Int, Int)], grid: Grid): Grid =
      queue.dequeueOption match
        case None                 => grid
        case Some(((i, j), rest)) =>
          if !isDamaged(grid, i, j) then go(rest, grid)
          else
            onlyShapeFit(grid, i, j) match
              case None        => go(rest, grid)
              case Some(shape) =>
                val updated =
                  grid.updated(i, grid(i).updated(j, Point.Trace(shape)))
                val next = Dir.values
                  .map(d => (i + d.di, j + d.dj))
                  .filter(isDamaged(updated, _, _))

                go(rest.enqueueAll(next), updated)

    val start = for
      i <- grid.indices
      j <- grid(i).indices
      if isDamaged(grid, i, j) && onlyShapeFit(grid, i, j).isDefined
    yield (i, j)

    go(Queue.from(start), grid)

  private def traces(grid: Grid): IndexedSeq[((Int, Int), Shape)] =
    for
      i <- grid.indices
      j <- grid(i).indices
      shape <- grid(i)(j) match
        case Point.Trace(shape) => Some(shape)
        case _                  => None
    yield ((i, j), shape)

  private def calcTime(grid: Grid): Long =
    traces(grid).map { case ((i, j), shape) =>
      shape.printTime.toLong * (1L + i + 1000L * j)
    }.sum

  private def loopLength(grid: Grid, start: (Int, Int)): Option[Int] =
    def walk(pos: (Int, Int), from: Dir, steps: Int): Option[Int] =
      if pos == start then Some(steps)
      else
        grid.lift(pos._1).flatMap(_.lift(pos._2)) match
          case Some(Point.Trace(s)) =>
            val d = s.dirs.find(_ != from).get
            walk((pos._1 + d.di, pos._2 + d.dj), d.opposite, steps + 1)
          case _ => None

    grid(start._1)(start._2) match
      case Point.Trace(s) =>
        val d = s.dirs.head
        walk((start._1 + d.di, start._2 + d.dj), d.opposite, 1)
      case _ => None

  private def fill(grid: Grid, damaged: List[(Int, Int)]): Option[Grid] =
    val openTiles = grid.iterator.flatten.count(_ != Point.Obstruction)

    def go(stack: List[(Grid, List[(Int, Int)])]): Option[Grid] = stack match
      case Nil              => None
      case (g, Nil) :: rest =>
        val start = traces(g).head._1
        if loopLength(g, start).contains(openTiles) then Some(g) else go(rest)
      case (g, (i, j) :: cs) :: rest =>
        val next = Shape.values.toList
          .filter(isShapeFit(g, i, j, _))
          .map(s => g.updated(i, g(i).updated(j, Point.Trace(s))))
          .filter(loopLength(_, (i, j)).forall(_ == openTiles))
          .map(_ -> cs)
        go(next ++ rest)

    go(List(grid -> damaged))

  private def parse(input: String): Grid =
    input.asLines.map(_.map(Point.parse).toVector).toVector

  def part1(input: String): Long = calcTime(bfs(parse(input)))

  def part2(input: String): Long =
    val grid = bfs(parse(input))
    val damaged = for
      i <- grid.indices.toList
      j <- grid(i).indices
      if grid(i)(j) == Point.Damaged
    yield (i, j)

    fill(grid, damaged).map(calcTime).get
