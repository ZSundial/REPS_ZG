package reps.domain

import java.time.Instant

case class Alert(
  alertType: String,
  source: EnergySource,
  message: String,
  timestamp: Instant
)
