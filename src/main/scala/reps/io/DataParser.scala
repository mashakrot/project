package reps.io

import reps.models.{EnergyData, EnergySource, SolarPanel, WindTurbine, HydropowerPlant}
import reps.errors.ErrorHandling
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.util.{Try, Success, Failure}

// CSV parsing and formatting
object DataParser {

  private val dateFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def parseEnergyDataLine(line: String): Try[EnergyData] = {
    Try {
      val parts = line.trim.split(",").map(_.trim)
      if (parts.length != 4) {
        throw new IllegalArgumentException(
          s"Invalid CSV format. It expected 4 fields and got ${parts.length}: $line"
        )
      }

      val timestamp = LocalDateTime.parse(parts(0), dateFormatter)
      val source = EnergySource.fromString(parts(1))
        .getOrElse(throw new IllegalArgumentException(s"Invalid source: ${parts(1)}"))
      val power = parts(2).toDouble
      val status = parts(3)

      if (power < 0) {
        throw new IllegalArgumentException(s"Power cannot be negative: $power")
      }

      if (!List("operational", "malfunction", "maintenance").contains(status)) {
        throw new IllegalArgumentException(s"Invalid status: $status")
      }

      EnergyData(timestamp, source, power, status)
    }
  }


  def parseEnergyDataLines(lines: List[String]): Try[List[EnergyData]] = {
    val cleanedLines = lines
      .filterNot(_.trim.isEmpty)
      .filterNot(_.trim.startsWith("#"))

    if (cleanedLines.isEmpty) {
      Success(List())
    } else {
      val parsedLines = cleanedLines.map(parseEnergyDataLine)
      sequenceTry(parsedLines)
    }
  }


  def sequenceTry[A](trys: List[Try[A]]): Try[List[A]] = {
    @scala.annotation.tailrec
    def loop(
      remaining: List[Try[A]],
      accumulator: List[A]
    ): Try[List[A]] = remaining match {
      case Nil => Success(accumulator.reverse)
      case Failure(e) :: _ => Failure(e)
      case Success(x) :: xs => loop(xs, x :: accumulator)
    }

    loop(trys, List())
  }


  def formatEnergyDataLine(data: EnergyData): String = {
    val timestamp = data.timestamp.format(dateFormatter)

    val source = data.source match {
      case SolarPanel => "solar"
      case WindTurbine => "wind"
      case HydropowerPlant => "hydro"
    }
    val power = f"${data.powerGenerated}%.2f"
    s"$timestamp,$source,$power,${data.equipmentStatus}"
  }


  def generateHeader: String = "timestamp,source,powerGenerated,equipmentStatus"


  def formatEnergyDataList(data: List[EnergyData]): List[String] =
    data.map(formatEnergyDataLine)

}
