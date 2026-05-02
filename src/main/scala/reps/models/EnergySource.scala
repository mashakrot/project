package reps.models

// Energy sources: solar, wind, hydropower
sealed trait EnergySource {
  def name: String
  def maxCapacity: Double
}


case object SolarPanel extends EnergySource {
  val name = "Solar Panel"
  val maxCapacity = 100.0
}


case object WindTurbine extends EnergySource {
  val name = "Wind Turbine"
  val maxCapacity = 500.0
}


case object HydropowerPlant extends EnergySource {
  val name = "Hydropower Plant"
  val maxCapacity = 1000.0
}


object EnergySource {
  def fromString(str: String): Option[EnergySource] = str.toLowerCase match {
    case "solar" | "solarpanel" => Some(SolarPanel)
    case "wind" | "windturbine" => Some(WindTurbine)
    case "hydro" | "hydropower" => Some(HydropowerPlant)
    case _ => None
  }


  def allSources: List[EnergySource] = List(SolarPanel, WindTurbine, HydropowerPlant)
}
