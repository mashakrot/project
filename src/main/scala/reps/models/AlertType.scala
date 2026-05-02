package reps.models

import java.time.LocalDateTime

sealed trait AlertType {
  def severity: String
}


case object LowEnergyOutput extends AlertType {
  override def severity: String = "medium"
}


case object EquipmentMalfunction extends AlertType {
  override def severity: String = "critical"
}


case object MaintenanceRequired extends AlertType {
  override def severity: String = "high"
}


// Alert record with metadata
case class Alert(
  alertType: AlertType,
  source: EnergySource,
  timestamp: LocalDateTime,
  message: String
) {
  def description: String = s"[${alertType.severity.toUpperCase}] ${source.name} - $message"
}


object Alert {
  def lowOutput(source: EnergySource, current: Double, threshold: Double): Alert =
    Alert(
      LowEnergyOutput,
      source,
      LocalDateTime.now(),
      s"Energy output ${current}kWh is below threshold ${threshold}kWh"
    )


  def malfunction(source: EnergySource): Alert =
    Alert(
      EquipmentMalfunction,
      source,
      LocalDateTime.now(),
      s"Equipment malfunction detected"
    )


  def maintenance(source: EnergySource, reason: String): Alert =
    Alert(
      MaintenanceRequired,
      source,
      LocalDateTime.now(),
      s"Maintenance required: $reason"
    )
}
