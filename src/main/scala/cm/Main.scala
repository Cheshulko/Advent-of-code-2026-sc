package cm

object Main:
  val days: Map[Int, Day] = Map(
    1 -> day01.Day01,
    2 -> day02.Day02,
    3 -> day03.Day03,
    4 -> day04.Day04,
    5 -> day05.Day05,
    6 -> day06.Day06,
    7 -> day07.Day07,
    8 -> day08.Day08,
    9 -> day09.Day09,
    10 -> day10.Day10,
    11 -> day11.Day11
  )

  private val usage =
    """Usage: sbt "run <day> <part(1|2)> <input_file>"
      |  e.g. sbt "run 1 1 in_small.txt"""".stripMargin

  private def parseArgs(
      args: List[String]
  ): Either[String, (Int, Int, String)] = args match
    case d :: p :: f :: Nil =>
      d.toIntOption.zip(p.toIntOption).map((d, p) => (d, p, f)).toRight(usage)
    case _ => Left(usage)

  def main(args: Array[String]): Unit =
    val result =
      for
        (dayN, part, file) <- parseArgs(args.toList)
        day <- days
          .get(dayN)
          .toRight(s"Day $dayN is not registered in cm.Main.days")
        solve <- part match
          case 1 => Right(day.part1)
          case 2 => Right(day.part2)
          case _ => Left("Invalid part. Expected 1 or 2.")
        input <- Input.read(dayN, file).toEither.left.map(_.getMessage)
      yield
        val start = System.nanoTime()
        val answer = solve(input)
        (answer, (System.nanoTime() - start) / 1_000_000)

    result match
      case Right((answer, ms)) =>
        println(answer)
        println(s"($ms ms)")
      case Left(err) =>
        Console.err.println(err)
        sys.exit(1)
