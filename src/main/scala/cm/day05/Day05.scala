package cm.day05

import cm.Day

object Day05 extends Day:
  private def parse(input: String): Seq[String] = input.trim.split(' ').toSeq

  private def seqsWithRep[A](xs: Seq[A], k: Int): Seq[Seq[A]] =
    (1 to k).foldLeft(Seq(Seq.empty[A]))((acc, _) =>
      for
        prefix <- acc
        x <- xs
      yield prefix :+ x
    )

  private def press(state: String, op: String): String = op match
    case "[oct]"     => state.toInt.toOctalString
    case "[bksp]"    => if state.length == 1 then "0" else state.dropRight(1)
    case s"[$x->$y]" => state.replace(x, y)
    case s"[/$x]"    => (state.toInt / x.toInt).toString
    case s"[*$x]"    => (state.toInt * x.toInt).toString
    case s"[$x]"     => state + x

  private def bfs(
      current: Set[String],
      ops: Seq[String],
      memo: Set[String]
  ): Set[String] =
    val next = current
      .flatMap(s => ops.map(press(s, _)))
      .filter(n => n.length <= 4 && !memo.contains(n))

    if next.isEmpty then memo
    else bfs(next, ops, memo ++ next)

  def part1(input: String): Int =
    val parts = parse(input)

    (1 to 3)
      .flatMap(seqsWithRep(parts, _))
      .map(_.foldLeft("0")(press).toInt)
      .distinct
      .sum

  def part2(input: String): Int =
    bfs(Set("0"), parse(input), Set("0")).map(_.toInt).sum
