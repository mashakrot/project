package reps.analysis

import reps.models.{EnergyData, EnergySource}
import java.time.LocalDateTime

// Search, sort, and organize data
object Search {

  def searchBySource(source: EnergySource)(data: List[EnergyData]): List[EnergyData] =
    data.filter(_.source == source)


  def searchByMinPower(threshold: Double)(data: List[EnergyData]): List[EnergyData] =
    data.filter(_.powerGenerated >= threshold)


  def searchByMaxPower(threshold: Double)(data: List[EnergyData]): List[EnergyData] =
    data.filter(_.powerGenerated <= threshold)


  def searchByTimestampRange(start: LocalDateTime, end: LocalDateTime)(data: List[EnergyData]): List[EnergyData] =
    data.filter { d => !d.timestamp.isBefore(start) && !d.timestamp.isAfter(end) }


  def searchOperational(data: List[EnergyData]): List[EnergyData] =
    data.filter(_.isOperational)


  def searchMalfunctioning(data: List[EnergyData]): List[EnergyData] =
    data.filter(_.equipmentStatus == "malfunction")


  def sortByPower(ascending: Boolean = true): List[EnergyData] => List[EnergyData] = { data =>
    if (ascending) data.sortBy(_.powerGenerated)
    else data.sortBy(_.powerGenerated).reverse
  }


  def sortByTimestamp(ascending: Boolean = true): List[EnergyData] => List[EnergyData] = { data =>
    if (ascending) data.sortBy(_.timestamp)
    else data.sortBy(_.timestamp).reverse
  }


  def sortByEfficiency(ascending: Boolean = true): List[EnergyData] => List[EnergyData] = { data =>
    if (ascending) data.sortBy(_.efficiency)
    else data.sortBy(_.efficiency).reverse
  }


  def findMaxPower(data: List[EnergyData]): Option[EnergyData] =
    if (data.isEmpty) None else Some(data.maxBy(_.powerGenerated))


  def findMinPower(data: List[EnergyData]): Option[EnergyData] =
    if (data.isEmpty) None else Some(data.minBy(_.powerGenerated))


  def groupBySource(data: List[EnergyData]): Map[EnergySource, List[EnergyData]] =
    data.groupBy(_.source)


  def groupByDate(data: List[EnergyData]): Map[String, List[EnergyData]] =
    data.groupBy { d =>
      val t = d.timestamp
      f"${t.getDayOfMonth}%02d/${t.getMonthValue}%02d/${t.getYear}"
    }


  def paginate(pageSize: Int, pageNumber: Int)(data: List[EnergyData]): Option[List[EnergyData]] = {
    if (pageSize <= 0 || pageNumber <= 0) None
    else {
      val startIdx = (pageNumber - 1) * pageSize
      val endIdx = startIdx + pageSize
      if (startIdx >= data.length) None
      else Some(data.slice(startIdx, endIdx))
    }
  }
}
