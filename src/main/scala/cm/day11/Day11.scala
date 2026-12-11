package cm.day11

import cm.Day
import cm.Input.asLines

import scala.collection.immutable.TreeMap

object Day11 extends Day:
  enum Op:
    case Add(n: Long)
    case Sub(n: Long)

  enum Cmp:
    case Lt, Gt

  case class Condition(cmp: Cmp, n: Long):
    def check(acc: Long): Boolean = cmp match
      case Cmp.Lt => acc < n
      case Cmp.Gt => acc > n

  case class Instruction(op: Op, cond: Option[Condition])

  private val AddRe = """acc = acc \+ (-?\d+)""".r
  private val SubRe = """acc = (-?\d+) - acc""".r
  private val CondRe = """acc ([<>]) (-?\d+)""".r

  private def parseOp(s: String): Op = s match
    case AddRe(n) => Op.Add(n.toLong)
    case SubRe(n) => Op.Sub(n.toLong)

  private def parseCond(s: String): Condition = s match
    case CondRe("<", n) => Condition(Cmp.Lt, n.toLong)
    case CondRe(">", n) => Condition(Cmp.Gt, n.toLong)

  private def parseInstruction(line: String): Instruction =
    line.split(" if ") match
      case Array(op)       => Instruction(parseOp(op), None)
      case Array(op, cond) => Instruction(parseOp(op), Some(parseCond(cond)))

  private def parse(input: String): List[Instruction] =
    input.asLines.map(parseInstruction)

  def part1(input: String): Long =
    parse(input).foldLeft(2026L) { (acc, ins) =>
      ins match
        case Instruction(Op.Add(n), None)                          => n + acc
        case Instruction(Op.Sub(n), None)                          => n - acc
        case Instruction(Op.Add(n), Some(cond)) if cond.check(acc) => n + acc
        case Instruction(Op.Sub(n), Some(cond)) if cond.check(acc) => n - acc
        case _                                                     => acc
    }

  private type Ranges = TreeMap[Long, Long]

  private val Bound = 1e18.toLong

  private def addSegment(ranges: Ranges, lo: Long, hi: Long, c: Long): Ranges =
    def cut(m: Ranges, k: Long): Ranges =
      if m.contains(k) then m
      else m.updated(k, m.maxBefore(k).fold(0L)(_._2))

    val m = cut(cut(ranges, lo), hi + 1)
    m.range(lo, hi + 1).foldLeft(m) { case (acc, (k, v)) =>
      acc.updated(k, v + c)
    }

  private def applyOp(op: Op, lo: Long, hi: Long): (Long, Long) = op match
    case Op.Add(n) => (lo + n, hi + n)
    case Op.Sub(n) => (n - hi, n - lo)

  private def split(
      cond: Condition,
      lo: Long,
      hi: Long
  ): ((Long, Long), (Long, Long)) =
    cond.cmp match
      case Cmp.Lt => ((lo, hi min (cond.n - 1)), (lo max cond.n, hi))
      case Cmp.Gt => ((lo max (cond.n + 1), hi), (lo, hi min cond.n))

  private def step(ranges: Ranges, ins: Instruction): Ranges =
    val pieces = ranges.iterator.zip(ranges.keysIterator.drop(1)).collect {
      case ((lo, c), next) if c != 0 => (lo, next - 1, c)
    }

    pieces.foldLeft(TreeMap.empty[Long, Long]) { case (acc, (lo, hi, c)) =>
      val parts = ins.cond match
        case None       => List(applyOp(ins.op, lo, hi))
        case Some(cond) =>
          val ((hLo, hHi), (fLo, fHi)) = split(cond, lo, hi)

          List(
            Option.when(hLo <= hHi)(applyOp(ins.op, hLo, hHi)),
            Option.when(fLo <= fHi)((fLo, fHi))
          ).flatten

      parts.foldLeft(acc) { case (a, (l, h)) => addSegment(a, l, h, c) }
    }

  def part2(input: String): Long =
    val init: Ranges = TreeMap(-Bound -> 1L, (Bound + 1) -> 0L)

    parse(input)
      .foldLeft(init)(step)
      .maxBefore(2027L)
      .fold(0L)(_._2)
