package reps.domain

import java.time.Instant

case class EnergyReading(
  source: EnergySource,
  timestamp: Instant,
  value: Double,
  unit: String
)
