package reps.monitoring

import reps.models.{EnergyData, EnergySource, SolarPanel, WindTurbine, HydropowerPlant}
import java.time.LocalDateTime
import scala.util.{Random, Success, Failure, Try}

// Simulated sensor readings
object Sensor {

  case class EnergyReading(
    source: EnergySource,
    powerGenerated: Double,
    timestamp: LocalDateTime
  ) {
    def toEnergyData(status: String = "operational"): EnergyData =
      EnergyData(timestamp, source, powerGenerated, status)
  }


  trait Sensor[T] {
    def read(): Try[T]
  }


  class SolarSensor extends Sensor[EnergyReading] {
    override def read(): Try[EnergyReading] = Try {
      val power = Random.nextDouble() * SolarPanel.maxCapacity
      EnergyReading(SolarPanel, power, LocalDateTime.now())
    }
  }


  class WindTurbineSensor extends Sensor[EnergyReading] {
    override def read(): Try[EnergyReading] = Try {
      val power = Random.nextDouble() * WindTurbine.maxCapacity
      EnergyReading(WindTurbine, power, LocalDateTime.now())
    }
  }


  class HydropowerSensor extends Sensor[EnergyReading] {
    override def read(): Try[EnergyReading] = Try {
      val power = Random.nextDouble() * HydropowerPlant.maxCapacity
      EnergyReading(HydropowerPlant, power, LocalDateTime.now())
    }
  }


  def readMultipleSensors(sensors: List[Sensor[EnergyReading]]): Try[List[EnergyReading]] = {
    val readings = sensors.map(_.read())
    sequenceTry(readings)
  }


  private def sequenceTry[A](trys: List[Try[A]]): Try[List[A]] = {
    @scala.annotation.tailrec
    def loop(remaining: List[Try[A]], accumulator: List[A]): Try[List[A]] = remaining match {
      case Nil => Success(accumulator.reverse)
      case Failure(e) :: _ => Failure(e)
      case Success(x) :: xs => loop(xs, x :: accumulator)
    }
    loop(trys, List())
  }
}
