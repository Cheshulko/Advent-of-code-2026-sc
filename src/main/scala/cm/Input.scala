package cm

import scala.io.Source
import scala.util.{Failure, Try, Using}

object Input:
  def dayDir(day: Int): String = f"day$day%02d"

  def read(day: Int, file: String): Try[String] =
    val path = s"${dayDir(day)}/$file"

    Option(getClass.getClassLoader.getResourceAsStream(path)) match
      case None =>
        Failure(java.io.FileNotFoundException(s"Resource not found: $path"))
      case Some(in) =>
        Using(Source.fromInputStream(in, "UTF-8"))(_.mkString.stripTrailing)

  def unsafeRead(day: Int, file: String): String = read(day, file).get

  extension (s: String) def asLines: List[String] = s.linesIterator.toList
