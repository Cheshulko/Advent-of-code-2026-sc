package cm.day01

import cm.Day
import cm.Input.*

object Day01 extends Day:
  private def frequencies(input: String): List[(Int, Int)] =
    input.asLines
      .map(_.toInt)
      .groupMapReduce(identity)(_ => 1)(_ + _)
      .toList

  def part1(input: String): Int = frequencies(input)
    .sortBy(-_._2)
    .take(3)
    .map(_._1)
    .product

  def part2(input: String): Int = frequencies(input)
    .sortBy(_._2)
    .take(3)
    .map(_._1)
    .product
