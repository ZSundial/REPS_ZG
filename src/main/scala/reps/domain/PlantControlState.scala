package reps.domain

case class PlantControlState(
    solarMode: String = "Tracking",
    windMode: String = "Normal",
    hydroMode: String = "Active"
  )