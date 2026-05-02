package reps.analysis

import reps.models.EnergyData
import java.time.LocalDateTime

// Filter data by time periods and criteria
object Filter {

  def filterByHour(hour: Int)(data: List[EnergyData]): Option[List[EnergyData]] = {
    if (hour < 0 || hour > 23) None
    else {
      val filtered = data.filter(_.timestamp.getHour == hour)
      if (filtered.isEmpty) None else Some(filtered)
    }
  }


  def filterByDay(day: Int, month: Int, year: Int)(data: List[EnergyData]): Option[List[EnergyData]] = {
    val filtered = data.filter { d =>
      val t = d.timestamp
      t.getDayOfMonth == day && t.getMonthValue == month && t.getYear == year
    }
    if (filtered.isEmpty) None else Some(filtered)
  }


  def filterByMonth(month: Int, year: Int)(data: List[EnergyData]): Option[List[EnergyData]] = {
    val filtered = data.filter { d =>
      val t = d.timestamp
      t.getMonthValue == month && t.getYear == year
    }
    if (filtered.isEmpty) None else Some(filtered)
  }


  def filterByDateRange(start: LocalDateTime, end: LocalDateTime)(data: List[EnergyData]): Option[List[EnergyData]] = {
    val filtered = data.filter { d =>
      !d.timestamp.isBefore(start) && !d.timestamp.isAfter(end)
    }
    if (filtered.isEmpty) None else Some(filtered)
  }


  def filterBySource(source: String)(data: List[EnergyData]): Option[List[EnergyData]] = {
    import reps.models.EnergySource
    EnergySource.fromString(source).flatMap { sourceEnum =>
      val filtered = data.filter(_.source == sourceEnum)
      if (filtered.isEmpty) None else Some(filtered)
    }
  }


  def filterByOutputThreshold(threshold: Double, above: Boolean = true)(data: List[EnergyData]): List[EnergyData] = {
    if (above) data.filter(_.powerGenerated >= threshold)
    else data.filter(_.powerGenerated < threshold)
  }


  def filterByStatus(operational: Boolean)(data: List[EnergyData]): List[EnergyData] = {
    if (operational) data.filter(_.isOperational)
    else data.filterNot(_.isOperational)
  }
}
