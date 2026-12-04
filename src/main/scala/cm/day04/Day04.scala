package cm.day04

import cm.Day
import cm.Input.asLines

object Day04 extends Day:
  private def solve(barcode: String): Int =
    (1 to barcode.length)
      .find(len =>
        barcode.indices
          .groupMap(_ % len)(barcode(_))
          .values
          .forall(_.filter(_ != '?').distinct.size <= 1)
      )
      .get

  def part1(input: String): Int = input.asLines.map(solve).sum

  def part2(input: String): Int = solve(input.asLines.mkString)
