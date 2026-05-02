package reps.errors

import scala.util.{Try, Success, Failure}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

// Error types and handling utilities
sealed trait RepsError {
  def message: String
}

case class InvalidDateFormat(date: String) extends RepsError {
  override def message: String =
    s"Invalid date format. Please enter the date in the format 'DD/MM/YYYY' " +
    s"You entered: '$date'. For example enter '${LocalDateTime.now().format(DateTimeFormatter.ofPattern("dd/MM/yyyy"))}' for today"
}


case class InvalidEnergyValue(value: String) extends RepsError {
  override def message: String = s"Invalid energy value: '$value'. Please enter a valid number"
}


case class NoDataAvailable(date: String) extends RepsError {
  override def message: String = s"No available data for the selected date $date. Please choose another date"
}


case class FileNotFound(path: String) extends RepsError {
  override def message: String = s"File not found at path: $path"
}


case class InvalidSourceType(source: String) extends RepsError {
  override def message: String = s"Invalid energy source: '$source'. Valid sources are solar, wind, hydro"
}


object ErrorHandling {

  def parseDouble(str: String): Option[Double] =
    Try(str.toDouble).toOption


  def parseInt(str: String): Option[Int] =
    Try(str.toInt).toOption


  def parseDate(dateStr: String): Option[java.time.LocalDate] = {
    val formatter = DateTimeFormatter.ofPattern("dd/MM/yyyy")
    Try(java.time.LocalDate.parse(dateStr, formatter)).toOption
  }


  def map2[A, B, C](a: Option[A], b: Option[B])(f: (A, B) => C): Option[C] =
    for {
      x <- a
      y <- b
    } yield f(x, y)


  def sequence[A](list: List[Option[A]]): Option[List[A]] = {
    @scala.annotation.tailrec
    def loop(remaining: List[Option[A]], accumulator: List[A]): Option[List[A]] =
      remaining match {
        case Nil => Some(accumulator.reverse)
        case None :: _ => None
        case Some(x) :: xs => loop(xs, x :: accumulator)
      }
    loop(list, List())
  }


  def formatError(error: RepsError): String = s"Error: ${error.message}"

}
