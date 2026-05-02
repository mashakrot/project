package reps.monitoring

import reps.models.{EnergyData, Alert, EnergySource, MaintenanceRequired}

// Alert detection system
object AlertSystem {

  def detectLowOutput(threshold: Double)(data: List[EnergyData]): List[Alert] = {
    data
      .filter(_.powerGenerated < threshold)
      .map(d => Alert.lowOutput(d.source, d.powerGenerated, threshold))
  }


  def detectMalfunction(data: List[EnergyData]): List[Alert] = {
    data
      .filter(_.equipmentStatus == "malfunction")
      .map(d => Alert.malfunction(d.source))
  }


  def detectMaintenance(data: List[EnergyData]): List[Alert] = {
    data
      .filter(_.equipmentStatus == "maintenance")
      .map(d => Alert.maintenance(d.source, "Maintenance mode active"))
  }


  def detectLowEfficiency(threshold: Double)(data: List[EnergyData]): List[Alert] = {
    data
      .filter(_.efficiency < threshold)
      .map { d =>
        Alert(
          MaintenanceRequired,
          d.source,
          d.timestamp,
          s"Low efficiency: ${String.format("%.2f", d.efficiency)}%"
        )
      }
  }


  def detectAllIssues(lowOutput: Double, efficiency: Double)(data: List[EnergyData]): List[Alert] = {
    val lowOutputAlerts = detectLowOutput(lowOutput)(data)
    val malfunctionAlerts = detectMalfunction(data)
    val maintenanceAlerts = detectMaintenance(data)
    val efficiencyAlerts = detectLowEfficiency(efficiency)(data)
    (lowOutputAlerts ::: malfunctionAlerts ::: maintenanceAlerts ::: efficiencyAlerts)
      .distinctBy(a => (a.source, a.timestamp))
  }


  def countAlertsBySeverity(alerts: List[Alert]): Map[String, Int] = {
    alerts.groupBy(_.alertType.severity).view.mapValues(_.length).toMap
  }


  def hasCriticalAlerts(alerts: List[Alert]): Boolean = {
    alerts.exists(_.alertType.severity == "critical")
  }


  def formatAlertsForDisplay(alerts: List[Alert]): List[String] = {
    alerts.map(a => s"[${a.timestamp}] ${a.description}")
  }
}
