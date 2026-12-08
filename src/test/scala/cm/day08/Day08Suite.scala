package cm.day08

import cm.Input
import cm.day08.Day08

class Day08Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(8, file)

  test("part1 small"):
    assertEquals(Day08.part1(input("in_small_1.txt")), "dceacbed")
  test("part2 small"):
    assertEquals(Day08.part2(input("in_small_1.txt")), "edebcaac")

  test("part1"):
    assertEquals(Day08.part1(input("in_1.txt")), "rdmrwmhvrwbqhvrd")
  test("part2"):
    assertEquals(Day08.part2(input("in_1.txt")), "dmbqrvrdmbqhvwrd")
