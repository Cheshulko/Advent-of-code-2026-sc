package cm.day10

import cm.Input
import cm.day10.Day10

class Day10Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(10, file)

  test("part1 small"):
    assertEquals(Day10.part1(input("in_small_1.txt")), 48384L)
  test("part2 small"):
    assertEquals(Day10.part2(input("in_small_1.txt")), 11424L)

  test("part1"):
    assertEquals(Day10.part1(input("in_1.txt")), 37430231040L)
  test("part2"):
    assertEquals(Day10.part2(input("in_1.txt")), 765478350L)
