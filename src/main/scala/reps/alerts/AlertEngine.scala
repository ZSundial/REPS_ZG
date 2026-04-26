package reps.alerts

import scala.annotation.tailrec

import reps.domain.{Alert, EnergyReading}

object AlertEngine {

  @tailrec
  private def stuckAlerts(
    xs: Seq[EnergyReading],
    window: Int,
    runStart: Option[EnergyReading],
    runLength: Int,
    acc: Vector[Alert]
  ): Vector[Alert] = xs match {
    case Seq() =>
      runStart match {
        case Some(start) if runLength >= window => acc :+ repeatedValueAlert(start, runLength)
        case _                                  => acc
      }
    case head +: tail =>
      runStart match {
        case None =>
          stuckAlerts(tail, window, Some(head), 1, acc)
        case Some(start) if head.value == start.value =>
          stuckAlerts(tail, window, Some(start), runLength + 1, acc)
        case Some(start) =>
          val nextAcc =
            if (runLength >= window) acc :+ repeatedValueAlert(start, runLength) else acc
          stuckAlerts(tail, window, Some(head), 1, nextAcc)
      }
  }

  private def lowAlert(reading: EnergyReading, threshold: Double): Alert =
    Alert(
      alertType = "LowOutput",
      source = reading.source,
      message = s"Low output on ${reading.source}: ${reading.value} ${reading.unit} below threshold ${threshold} ${reading.unit} at ${reading.timestamp}",
      timestamp = reading.timestamp
    )

  private def zeroValueAlert(reading: EnergyReading): Alert =
    Alert(
      alertType = "Malfunction",
      source = reading.source,
      message = s"Possible malfunction on ${reading.source}: zero or negative output ${reading.value} ${reading.unit} at ${reading.timestamp}",
      timestamp = reading.timestamp
    )

  private def repeatedValueAlert(start: EnergyReading, runLength: Int): Alert =
    Alert(
      alertType = "Malfunction",
      source = start.source,
      message = s"Possible malfunction on ${start.source}: value ${start.value} ${start.unit} repeated ${runLength} times starting at ${start.timestamp}",
      timestamp = start.timestamp
    )

  private def repeatedValueMalfunctions(window: Int)(readings: Seq[EnergyReading]): Seq[Alert] =
    if (window <= 1) Seq.empty
    else {
      readings
        .groupBy(_.source)
        .values
        .toSeq
        .flatMap(sourceReadings => stuckAlerts(sourceReadings, window, None, 0, Vector.empty).toSeq)
    }

  def lowOutput(threshold: Double)(readings: Seq[EnergyReading]): Seq[Alert] =
    readings.filter(_.value < threshold).map(reading => lowAlert(reading, threshold))

  def malfunction(stuckWindow: Int)(readings: Seq[EnergyReading]): Seq[Alert] = {
    val zeroValueRules: Seq[Alert] =
      readings.filter(_.value <= 0.0).map(zeroValueAlert)

    zeroValueRules ++ repeatedValueMalfunctions(stuckWindow)(readings)
  }

  def detectAll(threshold: Double, stuckWindow: Int)(readings: Seq[EnergyReading]): Seq[Alert] = {
    val rules: Seq[Seq[EnergyReading] => Seq[Alert]] = Seq(
      lowOutput(threshold),
      malfunction(stuckWindow)
    )

    rules.flatMap(rule => rule(readings))
  }
}
