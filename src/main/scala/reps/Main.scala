package reps

import reps.monitoring.{SystemMonitor, Sensor}
import reps.models.{EnergySource, EnergyData}
import reps.analysis.{Statistics, Filter, Search}
import reps.errors.ErrorHandling
import reps.io.FileHandler
import scala.io.StdIn.readLine
import java.time.LocalDateTime


object Main extends App {

  private val dataFilePath = "energy_data.csv"
  private val sensors: List[Sensor.Sensor[Sensor.EnergyReading]] = List(
    new Sensor.SolarSensor(),
    new Sensor.WindTurbineSensor(),
    new Sensor.HydropowerSensor()
  )

  println("Starting the renewable energy plant system\n")

  SystemMonitor.initialize(dataFilePath) match {
    case scala.util.Success(_) =>
      println("System ready for operation\n")
      mainMenu()
    case scala.util.Failure(e) =>
      println(s"Note: Data file not found. Starting with empty dataset.\n")
      mainMenu()
  }


  // shows the main menu and lets user pick what to do
  def mainMenu(): Unit = {
    var running = true
    while (running) {
      println("\n" + "="*5)
      println("Main Menu:")
      println("1. View System Status")
      println("2. Collect Sensor Data")
      println("3. Analyze Data")
      println("4. Search & Filter Data")
      println("5. View Alerts")
      println("6. Generate Report")
      println("7. Exit")
      // println("\n")
      print("Please select option from 1-7: ")

      val choice = readLine().trim
      choice match {
        case "1" => viewStatus()
        case "2" => collectData()
        case "3" => analyzeData()
        case "4" => searchAndFilter()
        case "5" => viewAlerts()
        case "6" => generateReport()
        case "7" =>
          println("Thank you for using the system")
          running = false
        case _ => println("It is invalid option. please try again")
      }
    }
  }

  
  // shows what's happening in the system right now
  def viewStatus(): Unit = {
    println("\n" + "-"*5)
    SystemMonitor.displayStatus()
    val summary = SystemMonitor.getSummary
    println("Summary Statistics:")
    summary.foreach { case (key, value) =>
      val formattedValue = value match {
        case d: Double => String.format("%.2f", d)
        case _ => value.toString
      }
      println(f"  $key%-20s: $formattedValue")
    }
  }

  //   grabs fresh sensor readings and saves them
  def collectData(): Unit = {
    println("\n" + "-"*5)
    println("Sensor data collection")
    println("\n")
    print("Enter number of readings to collect (default 1): ")
    val countStr = readLine().trim
    val count = ErrorHandling.parseInt(countStr).getOrElse(1)

    for (i <- 1 to count) {
      println(s"\n[$i/$count] Collecting sensor data...")
      SystemMonitor.collectSensorData(sensors, dataFilePath) match {
        case scala.util.Success(_) =>
          println("Data collection was successful")
        case scala.util.Failure(e) =>
          println(s"Error: ${e.getMessage}")
      }
    }

    println("\nData collection completed")
  }

  //  looks at energy data in different ways
  def analyzeData(): Unit = {
    println("\n" + "-"*5)
    println("Data analysis")
    println("\n")

    println("1. Analyze by Time Period (Hour/Day/Month)")

    println("2. Analyze by Energy Source")
    println("3. View Full Statistics")
    println("4. Back to Main Menu")
    print("Select option from 1-4: ")

    val choice = readLine().trim
    choice match {
      case "1" => analyzeByPeriod()
      case "2" => analyzeBySource()
      case "3" => viewFullStatistics()
      case "4" => ()
      case _ => println("Invalid option")
    }
  }

  // break down energy data by time periods (hourly, daily, monthly)
  def analyzeByPeriod(): Unit = {
    println("\nAnalyze by Period:")
    println("1. By Hour")
    println("2. By Day")
    println("3. By Month")
    print("Select from 1-3: ")

    val periodChoice = readLine().trim
    val period = periodChoice match {
      case "1" => "hour"
      case "2" => "day"
      case "3" => "month"
      case _ => return
    }

    print(s"Enter $period number: ")
    val valueStr = readLine().trim
    ErrorHandling.parseInt(valueStr) match {
      case Some(value) =>
        val result = SystemMonitor.analyzeDataPeriod(period, value)
        println("\nAnalysis Results:")
        result.foreach { case (key, value) =>
          value match {
            case map: Map[_, _] =>
              println(s"\n$key:")
              map.asInstanceOf[Map[String, String]].foreach { case (k, v) =>
                println(f"  $k%-15s: $v")
              }
            case _ => println(f"  $key: $value")
          }
        }
      case None =>
        println(ErrorHandling.formatError(reps.errors.InvalidEnergyValue(valueStr)))
    }
  }

  
  //  see how each energy source is performing
  def analyzeBySource(): Unit = {
    println("\nAnalysis by Energy Source:")
    val data = SystemMonitor.getCurrentAlerts.map(_.source).distinct
    if (data.isEmpty) {
      println("No data available")
      return
    }

    EnergySource.allSources.zipWithIndex.foreach { case (source, idx) =>
      println(s"${idx + 1}. ${source.name}")
    }
    print("Select source (1-3): ")

    val choice = readLine().trim
    val sourceIdx = ErrorHandling.parseInt(choice).getOrElse(-1) - 1
    if (sourceIdx >= 0 && sourceIdx < EnergySource.allSources.length) {
      // can add detailed analysis by source here later
      println("Analysis available in full statistics view")
    } else {
      println("It is invalid selection")
    }
  }

  
  //  shows all the stats we've gathered
  
  def viewFullStatistics(): Unit = {
    val report = SystemMonitor.generateReport
    println("\n" + report)
  }

  //find and filter energy data however you want
  def searchAndFilter(): Unit = {
    println("\n" + "-"*5)
    println("Search and Filter data")
    println("\n")
    println("1. Search by Energy Source")
    println("2. Search by Power Output")
    println("3. Filter by Date")
    println("4. Find Malfunctioning Equipment")
    println("5. Back to Main Menu")
    print("Select option from 1-5: ")

    val choice = readLine().trim
    choice match {
      case "1" => searchBySource()
      case "2" => searchByPower()
      case "3" => filterByDate()
      case "4" => findMalfunctions()
      case "5" => ()
      case _ => println("Invalid option")
    }
  }

  
  //  find all readings from a specific energy source
  def searchBySource(): Unit = {
    println("\nEnergy Sources:")
    println("1. Solar Panel")
    println("2. Wind Turbine")
    println("3. Hydropower Plant")
    print("Select from 1-3: ")

    val sourceChoice = readLine().trim
    val sourceName = sourceChoice match {
      case "1" => Some("solar")
      case "2" => Some("wind")
      case "3" => Some("hydro")
      case _ => None
    }

    sourceName.foreach { name =>
      SystemMonitor.searchData("source", name) match {
        case scala.util.Success(results) =>
          println(f"\nFound ${results.length} records for $name")
          results.take(5).foreach { data =>
            println(f"  ${data.timestamp} - ${data.powerGenerated}%.2f kWh (${data.equipmentStatus})")
          }
          if (results.length > 5) println(s"  ... and ${results.length - 5} more")
        case scala.util.Failure(e) =>
          println(s"Error: ${e.getMessage}")
      }
    }
  }

//  find readings above a certain power level
  def searchByPower(): Unit = {
    print("Enter minimum power threshold (kWh): ")
    val powerStr = readLine().trim
    ErrorHandling.parseDouble(powerStr) match {
      case Some(power) =>
        SystemMonitor.searchData("power_above", power.toString) match {
          case scala.util.Success(results) =>
            println(f"\nFound ${results.length} records above $power kWh")
            results.take(5).foreach { data =>
              println(f"  ${data.timestamp} - ${data.source.name}: ${data.powerGenerated}%.2f kWh")
            }
            if (results.length > 5) println(s"  ... and ${results.length - 5} more")
          case scala.util.Failure(e) =>
            println(s"Error: ${e.getMessage}")
        }
      case None =>
        println(ErrorHandling.formatError(reps.errors.InvalidEnergyValue(powerStr)))
    }
  }

  //  look up what happened on a specific date
  def filterByDate(): Unit = {
    print("Enter date (DD/MM/YYYY): ")
    val dateStr = readLine().trim
    ErrorHandling.parseDate(dateStr) match {
      case Some(date) =>
        val dateTime = date.atStartOfDay()
        val endDateTime = dateTime.plusDays(1).minusSeconds(1)
        Filter.filterByDateRange(dateTime, endDateTime)(SystemMonitor.getCurrentAlerts.map { alert =>
          EnergyData(alert.timestamp, alert.source, 0.0, "")
        }) match {
          case Some(results) =>
            println(f"\nFound ${results.length} records for $dateStr")
          case None =>
            println(s"No data available for $dateStr")
        }
      case None =>
        println(ErrorHandling.formatError(reps.errors.InvalidDateFormat(dateStr)))
    }
  }

  //  see which equipment is broken or needs attention
  def findMalfunctions(): Unit = {
    SystemMonitor.searchData("malfunction", "") match {
      case scala.util.Success(results) =>
        if (results.isEmpty) {
          println("\nNo malfunctions detected")
        } else {
          println(f"\nFound ${results.length} malfunction(s):")
          results.foreach { data =>
            println(f"  ${data.timestamp} - ${data.source.name}")
          }
        }
      case scala.util.Failure(e) =>
        println(s"Error: ${e.getMessage}")
    }
  }

  
  // check what problems need attention
  
  def viewAlerts(): Unit = {
    println("\n" + "-"*5)
    println("System alerts")
    println("\n")
    val alerts = SystemMonitor.getCurrentAlerts
    if (alerts.isEmpty) {
      println("No active alerts")
    } else {
      println(s"Total active alerts: ${alerts.length}\n")

      // organize alerts by how serious they are
      val bySeverity = alerts.groupBy(_.alertType.severity)
      val severityOrder = List("critical", "high", "medium", "low")

      severityOrder.foreach { severity =>
        bySeverity.get(severity).foreach { severityAlerts =>
          println(s"${severity} (${severityAlerts.length}):")
          severityAlerts.take(3).foreach { alert =>
            println(f"  [${alert.timestamp}] ${alert.source.name}: ${alert.message}")
          }
          if (severityAlerts.length > 3) {
            println(s"  ... and ${severityAlerts.length - 3} more")
          }
        }
      }
    }
  }

  //  create a full summary report and optionally save it
  def generateReport(): Unit = {
    println("\n" + "-"*5)
    val report = SystemMonitor.generateReport
    println(report)

    print("Save report to file? (y/n): ")
    if (readLine().trim.toLowerCase == "y") {
      val timestamp = java.time.LocalDateTime.now()
        .format(java.time.format.DateTimeFormatter.ofPattern("yyyyMMdd_HHmmss"))
      val filename = s"reps_report_$timestamp.txt"
      try {
        val writer = new java.io.FileWriter(filename)
        writer.write(report)
        writer.close()
        println(s"Report saved to $filename")
      } catch {
        case e: Exception =>
          println(s"Error saving report: ${e.getMessage}")
      }
    }
  }
}
