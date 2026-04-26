package reps.domain

/**
 * Time period options for filtering energy data.
 */
sealed trait TimePeriod

object TimePeriod {
  case object Hourly extends TimePeriod
  case object Daily extends TimePeriod
  case object Weekly extends TimePeriod
  case object Monthly extends TimePeriod
}
