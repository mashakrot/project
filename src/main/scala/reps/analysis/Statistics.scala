package reps.analysis

import reps.models.EnergyData
import scala.annotation.tailrec

// Statistical functions: mean, median, mode, range, midrange
object Statistics {

  def calculateMean(data: List[Double]): Option[Double] = {
    if (data.isEmpty) None
    else {
      @tailrec
      def sumTailRec(remaining: List[Double], accumulator: Double): Double = remaining match {
        case Nil => accumulator
        case x :: xs => sumTailRec(xs, accumulator + x)
      }
      Some(sumTailRec(data, 0.0) / data.length)
    }
  }


  def calculateMedian(data: List[Double]): Option[Double] = {
    if (data.isEmpty) None
    else {
      val sorted = data.sorted
      val n = sorted.length
      if (n % 2 == 1) Some(sorted(n / 2))
      else Some((sorted(n / 2 - 1) + sorted(n / 2)) / 2.0)
    }
  }


  def calculateMode(data: List[Double]): Option[List[Double]] = {
    if (data.isEmpty) None
    else {
      val frequencies = data.groupBy(identity).view.mapValues(_.length).toMap
      val maxFreq = frequencies.values.max
      val modes = frequencies.filter(_._2 == maxFreq).keys.toList.sorted
      Some(modes)
    }
  }


  def calculateRange(data: List[Double]): Option[Double] = {
    if (data.isEmpty) None
    else {
      @tailrec
      def findMinMax(remaining: List[Double], min: Double, max: Double): (Double, Double) =
        remaining match {
          case Nil => (min, max)
          case x :: xs =>
            val newMin = if (x < min) x else min
            val newMax = if (x > max) x else max
            findMinMax(xs, newMin, newMax)
        }
      val (min, max) = findMinMax(data.tail, data.head, data.head)
      Some(max - min)
    }
  }


  def calculateMidrange(data: List[Double]): Option[Double] = {
    if (data.isEmpty) None
    else {
      @tailrec
      def findMinMax(remaining: List[Double], min: Double, max: Double): (Double, Double) =
        remaining match {
          case Nil => (min, max)
          case x :: xs =>
            val newMin = if (x < min) x else min
            val newMax = if (x > max) x else max
            findMinMax(xs, newMin, newMax)
        }
      val (min, max) = findMinMax(data.tail, data.head, data.head)
      Some((min + max) / 2.0)
    }
  }


  def getFullAnalysis(data: List[Double]): Map[String, String] = {
    val mean = calculateMean(data).map(format).getOrElse("N/A")
    val median = calculateMedian(data).map(format).getOrElse("N/A")
    val mode = calculateMode(data).map(_.map(format).mkString(", ")).getOrElse("N/A")
    val range = calculateRange(data).map(format).getOrElse("N/A")
    val midrange = calculateMidrange(data).map(format).getOrElse("N/A")

    Map(
      "Mean" -> mean,
      "Median" -> median,
      "Mode" -> mode,
      "Range" -> range,
      "Midrange" -> midrange,
      "Count" -> data.length.toString,
      "Min" -> data.minOption.map(format).getOrElse("N/A"),
      "Max" -> data.maxOption.map(format).getOrElse("N/A")
    )
  }


  def extractPowerValues(data: List[EnergyData]): List[Double] = data.map(_.powerGenerated)


  def analyzeBySource(data: List[EnergyData]): Map[String, Map[String, String]] = {
    data.groupBy(_.source.name).map { case (sourceName, sourceData) =>
      (sourceName, getFullAnalysis(extractPowerValues(sourceData)))
    }
  }

  private def format(value: Double): String = f"$value%.2f"

}
