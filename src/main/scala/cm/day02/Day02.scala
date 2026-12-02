package cm.day02

import cm.Day

object Day02 extends Day:
  private val pattern: String = "roygbv"
  private def flow: Iterator[Char] =
    Iterator.continually(pattern).flatten

  def dist(s: String, f: Iterator[Char] = flow): List[Int] =
    val seq = s.iterator
      .scanLeft((f.zipWithIndex.drop(1), 0)) { case ((f, _), color) =>
        val rest = f.dropWhile(_._1 != color)
        val (_, idx) = rest.next()

        (rest, idx)
      }
      .map(_._2)
      .toList

    seq.zip(seq.drop(1)).map((a, b) => b - a)

  def part1(input: String): Int = dist(input.trim).sum

  def part2(input: String): Int =
    val freq = input.trim.groupMapReduce(identity)(_ => 1)(_ + _)

    val n = pattern.length
    val ranges = pattern.zipWithIndex
      .map((c, i) => c -> (n to 1 by -1).map(d => (d, pattern((i + d) % n))))
      .toMap

    val better = Iterator
      .unfold((freq, 'r')) { (f, cur) =>
        ranges(cur)
          .find((_, c) => f.getOrElse(c, 0) > 0)
          .map((_, c) => (c, (f.updated(c, f(c) - 1), c)))
      }
      .mkString

    dist(better).sum
