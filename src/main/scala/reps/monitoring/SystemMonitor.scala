package reps.monitoring

import reps.models.{EnergyData, Alert, EnergySource}
import reps.analysis.{Statistics, Filter, Search}
import reps.io.{FileHandler, DataParser}
import scala.util.{Try, Success, Failure}

// System monitor and orchestrator
object SystemMonitor {

  private var currentAlerts: List[Alert] = List()
  private var collectedData: List[EnergyData] = List()

  def initialize(dataFilePath: String): Try[Unit] = {
    for {
      data <- FileHandler.loadDataFromFile(dataFilePath)
    } yield {
      collectedData = data
      println(s"System initialized with ${data.length} records loaded from file")
    }
  }


  def performHealthCheck(lowOutput: Double = 20.0, efficiency: Double = 30.0): Map[String, Any] = {
    val allAlerts = AlertSystem.detectAllIssues(lowOutput, efficiency)(collectedData)
    currentAlerts = allAlerts

    val alertsBySeverity = AlertSystem.countAlertsBySeverity(allAlerts)
    val hasCritical = AlertSystem.hasCriticalAlerts(allAlerts)

    val energyBySource = collectedData.groupBy(_.source).view.mapValues { data =>
      Statistics.extractPowerValues(data).sum
    }.toMap

    Map(
      "timestamp" -> java.time.LocalDateTime.now(),
      "totalRecords" -> collectedData.length,
      "activeAlerts" -> allAlerts.length,
      "criticalAlerts" -> allAlerts.count(_.alertType.severity == "critical"),
      "systemStatus" -> (if (hasCritical) "Critical" else "OK"),
      "totalEnergyGenerated" -> energyBySource.values.sum,
      "energyBySource" -> energyBySource
    )
  }


  def displayStatus(): Unit = {
    val status = performHealthCheck()
    println("\n" + "="*5)
    println("System status report")
    println("\n")
    println(s"Timestamp: ${status("timestamp")}")
    println(s"Total records: ${status("totalRecords")}")
    println(s"System status: ${status("systemStatus")}")
    println(s"Active alerts: ${status("activeAlerts")}")
    println(s"Critical alerts: ${status("criticalAlerts")}")
    println(s"Total energy generated: ${String.format("%.2f", status("totalEnergyGenerated").asInstanceOf[Double])} kWh")

    val energyBySource = status("energyBySource").asInstanceOf[Map[EnergySource, Double]]
    println("\nEnergy by source:")
    energyBySource.foreach { case (source, power) =>
      println(f"  ${source.name}%-20s: ${power}%.2f kWh")
    }

    if (currentAlerts.nonEmpty) {
      println("\n" + "-"*5)
      println("Active alerts:")
      currentAlerts.take(10).foreach { alert =>
        println(s"  ${alert.description}")
      }
      if (currentAlerts.length > 10) {
        println(s"  ... and ${currentAlerts.length - 10} more alerts")
      }
    }
    println("="*5 + "\n")
  }


  def getCurrentAlerts: List[Alert] = currentAlerts


  def collectSensorData(sensors: List[Sensor.Sensor[Sensor.EnergyReading]], dataFilePath: String): Try[Unit] = {
    for {
      readings <- Sensor.readMultipleSensors(sensors)
    } yield {
      val newData = readings.map(_.toEnergyData())
      collectedData = collectedData ::: newData

      FileHandler.appendDataToFile(dataFilePath, newData) match {
        case Success(_) =>
          println(s"Collected ${newData.length} sensor readings and saved to file")
        case Failure(e) =>
          println(s"Failed to save data: ${e.getMessage}")
      }
    }
  }


  def analyzeDataPeriod(period: String, value: Int): Map[String, Any] = {
    val filteredData = period.toLowerCase match {
      case "hour" => Filter.filterByHour(value)(collectedData).getOrElse(List())
      case "day" => collectedData.filter(_.timestamp.getDayOfMonth == value)
      case "month" => collectedData.filter(_.timestamp.getMonthValue == value)
      case _ => collectedData
    }

    if (filteredData.isEmpty) {
      Map("error" -> s"No data found for $period=$value")
    } else {
      val values = Statistics.extractPowerValues(filteredData)
      val analysis = Statistics.getFullAnalysis(values)

      Map(
        "period" -> period,
        "periodValue" -> value,
        "recordCount" -> filteredData.length,
        "statistics" -> analysis
      )
    }
  }


  def searchData(searchType: String, query: String): Try[List[EnergyData]] = Try {
    searchType.toLowerCase match {
      case "source" =>
        EnergySource.fromString(query)
          .map(Search.searchBySource(_)(collectedData))
          .getOrElse(List())
      case "power_above" =>
        Search.searchByMinPower(query.toDouble)(collectedData)
      case "malfunction" =>
        Search.searchMalfunctioning(collectedData)
      case _ => List()
    }
  }


  def getSummary: Map[String, Any] = {
    val recordCount = collectedData.length
    val values = Statistics.extractPowerValues(collectedData)

    Map(
      "recordCount" -> recordCount,
      "sourceCount" -> collectedData.map(_.source).distinct.length,
      "totalEnergyGenerated" -> values.sum,
      "averagePower" -> (if (recordCount > 0) values.sum / recordCount else 0),
      "highestPower" -> values.maxOption.getOrElse(0.0),
      "lowestPower" -> values.minOption.getOrElse(0.0),
      "operationalCount" -> collectedData.count(_.isOperational),
      "malfunctionCount" -> collectedData.count(_.equipmentStatus == "malfunction"),
      "activeAlerts" -> currentAlerts.length
    )
  }


  def generateReport: String = {
    val sb = new StringBuilder
    sb.append("Full report of Renewable energy plant system\n")
    sb.append("="*5 + "\n")
    sb.append(s"Generated: ${java.time.LocalDateTime.now()}\n")
    sb.append(s"Total Records: ${collectedData.length}\n\n")

    if (collectedData.nonEmpty) {
      sb.append("Overall Statistics:\n")
      val allValues = Statistics.extractPowerValues(collectedData)
      val analysis = Statistics.getFullAnalysis(allValues)
      analysis.foreach { case (key, value) =>
        sb.append(f"  $key%-15s: $value\n")
      }
    }

    if (currentAlerts.nonEmpty) {
      sb.append("\nActive Alerts:\n")
      currentAlerts.foreach { alert =>
        sb.append(s"  ${alert.description}\n")
      }
    } else {
      sb.append("\nNo active alerts.\n")
    }

    sb.toString()
  }
}
