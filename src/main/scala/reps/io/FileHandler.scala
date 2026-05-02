package reps.io

import reps.models.EnergyData
import java.io.{File, FileWriter, BufferedReader, FileReader, PrintWriter}
import scala.io.Source
import scala.util.{Try, Using}

// CSV file operations
object FileHandler {

  def loadDataFromFile(filePath: String): Try[List[EnergyData]] = {
    Try {
      val file = new File(filePath)
      if (!file.exists()) {
        throw new java.io.FileNotFoundException(s"File not found: $filePath")
      }

      val source = Source.fromFile(file)
      try {
        val lines = source.getLines().toList
        if (lines.isEmpty) {
          List()
        } else {
          val dataLines = if (lines.head.contains("timestamp")) lines.tail else lines
          DataParser.parseEnergyDataLines(dataLines) match {
            case scala.util.Success(data) => data
            case scala.util.Failure(e) => throw e
          }
        }
      } finally {
        source.close()
      }
    }
  }


  def saveDataToFile(filePath: String, data: List[EnergyData]): Try[Unit] = {
    Try {
      val file = new File(filePath)

      val parentDir = file.getParentFile
      if (parentDir != null && !parentDir.exists()) {
        parentDir.mkdirs()
      }

      val writer = new PrintWriter(new FileWriter(file, false))
      try {
        writer.println(DataParser.generateHeader)

        data.foreach { energyData =>
          writer.println(DataParser.formatEnergyDataLine(energyData))
        }

        writer.flush()
      } finally {
        writer.close()
      }
    }
  }


  def appendDataToFile(filePath: String, data: List[EnergyData]): Try[Unit] = {
    Try {
      val file = new File(filePath)

      if (!file.exists()) {
        val writer = new PrintWriter(new FileWriter(file, false))
        try {
          writer.println(DataParser.generateHeader)
          writer.flush()
        } finally {
          writer.close()
        }
      }

      val writer = new PrintWriter(new FileWriter(file, true))
      try {
        data.foreach { energyData =>
          writer.println(DataParser.formatEnergyDataLine(energyData))
        }
        writer.flush()
      } finally {
        writer.close()
      }
    }
  }


  def loadDataForDate(filePath: String, dateStr: String): Try[Option[List[EnergyData]]] = {
    for {
      allData <- loadDataFromFile(filePath)
      date <- Try(java.time.LocalDate.parse(
        dateStr,
        java.time.format.DateTimeFormatter.ofPattern("dd/MM/yyyy")
      ))
    } yield {
      val filteredData = allData.filter(_.timestamp.toLocalDate == date)
      if (filteredData.isEmpty) None else Some(filteredData)
    }
  }


  def getFileStats(filePath: String): Try[Map[String, Any]] = {
    for {
      data <- loadDataFromFile(filePath)
    } yield {
      if (data.isEmpty) {
        Map("recordCount" -> 0)
      } else {
        val timestamps = data.map(_.timestamp)
        val earliestTime = timestamps.minBy(_.toEpochSecond(java.time.ZoneOffset.UTC))
        val latestTime = timestamps.maxBy(_.toEpochSecond(java.time.ZoneOffset.UTC))

        Map(
          "recordCount" -> data.length,
          "earliestDate" -> earliestTime.toLocalDate,
          "latestDate" -> latestTime.toLocalDate,
          "sources" -> data.map(_.source.name).distinct.mkString(", "),
          "uniqueSources" -> data.map(_.source).distinct.length
        )
      }
    }
  }


  def backupFile(filePath: String): Try[String] = {
    Try {
      val file = new File(filePath)
      if (!file.exists()) {
        throw new java.io.FileNotFoundException(s"File not found: $filePath")
      }

      val timestamp = java.time.LocalDateTime.now()
        .format(java.time.format.DateTimeFormatter.ofPattern("yyyyMMdd_HHmmss"))

      val extension = if (filePath.contains(".")) filePath.substring(filePath.lastIndexOf(".")) else ""
      val baseName = if (filePath.contains(".")) filePath.substring(0, filePath.lastIndexOf(".")) else filePath

      val backupPath = s"${baseName}_backup_$timestamp$extension"

      val source = Source.fromFile(file)
      try {
        val content = source.mkString
        val writer = new PrintWriter(new FileWriter(backupPath, false))
        try {
          writer.print(content)
          writer.flush()
        } finally {
          writer.close()
        }
      } finally {
        source.close()
      }

      backupPath
    }
  }


  def deleteFile(filePath: String): Try[Boolean] = {
    Try {
      val file = new File(filePath)
      file.delete()
    }
  }
}
