package cm.day07

import cm.Input
import cm.day07.Day07

class Day07Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(7, file)

  test("part1 small"):
    assertEquals(Day07.part1(input("in_small_1.txt")), "10185,13797")

  test("part1"):
    assertEquals(Day07.part1(input("in_1.txt")), "14500,16325")
  test("part2"):
    assertEquals(Day07.part2(input("in_2.txt")), "19344,15159")
