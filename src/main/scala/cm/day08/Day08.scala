package cm.day08

import cm.Day
import cm.Input.asLines

object Day08 extends Day:
  private def lenAndStep(len: Long, pos: Long): (Long, Long) =
    Iterator
      .iterate((len, 0L)) { case (l, step) => (l + step + 1, step + 1) }
      .find(_._1 >= pos)
      .get

  private def search(seed: String, pos: Long): Char =
    val (len, step) = lenAndStep(seed.length, pos)

    if step == 0 then seed(pos.toInt - 1)
    else search(seed, step + len - pos)

  def solve(input: String, offset: Long = 0): String =
    val List(
      s"Seed: $seed",
      s"Password start: $start",
      s"Password length: $length"
    ) = input.asLines.take(3).toList: @unchecked

    val from = start.toLong + offset
    (from until from + length.toLong).map(search(seed, _)).mkString

  def part1(input: String): String = solve(input)

  def part2(input: String): String = solve(input, 100000000000000L)
