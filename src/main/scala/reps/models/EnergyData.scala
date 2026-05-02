package reps.models

import java.time.LocalDateTime

// Immutable energy reading record
case class EnergyData(
  timestamp: LocalDateTime,
  source: EnergySource,
  powerGenerated: Double,
  equipmentStatus: String
) {
  def isOperational: Boolean = equipmentStatus == "operational"

  def efficiency: Double = (powerGenerated / source.maxCapacity) * 100.0
}


object EnergyData {
  def create(timestamp: LocalDateTime, source: EnergySource, power: Double): EnergyData =
    EnergyData(timestamp, source, power, "operational")
}
