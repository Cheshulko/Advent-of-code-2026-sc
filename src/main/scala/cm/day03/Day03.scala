package cm.day03

import cm.Day
import cm.Input.asLines

object Day03 extends Day:
  private def solve(input: String, shifted: Boolean = false): Int =
    val grid = input.asLines.toVector
    val n = grid.length
    val m = grid.head.length

    (for {
      i <- 0 until n
      j <- 0 until m
      size <- 1 until (n - i).min(m - j)
      shift <- if shifted then 0 until size else 0 until 1
      if grid(i)(j + shift) == '#'
        && grid(i + shift)(j + size) == '#'
        && grid(i + size - shift)(j) == '#'
        && grid(i + size)(j + size - shift) == '#'
    } yield 1).sum

  def part1(input: String): Int = solve(input)

  def part2(input: String): Int = solve(input, shifted = true)
