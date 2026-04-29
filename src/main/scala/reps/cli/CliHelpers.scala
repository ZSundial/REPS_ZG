package reps.cli

import java.nio.file.{Path, Paths}
import java.time.{Instant, LocalDate, ZoneOffset}

import reps.analysis.Statistics
import reps.domain.{Alert, AppError, EnergyReading, EnergySource, PlantControlState, TimePeriod}

object CliHelpers {

  def parseEnergySource(input: String): Either[AppError, EnergySource] =
    input.trim.toLowerCase match {
      case "1" | "solar" => Right(EnergySource.Solar)
      case "2" | "wind"  => Right(EnergySource.Wind)
      case "3" | "hydro" => Right(EnergySource.Hydro)
      case other            =>
        Left(AppError.ValidationError(
          field = "source",
          expected = "1/2/3 or solar/wind/hydro",
          actual = other
        ))
    }

  def parsePositiveInt(input: String, fieldName: String): Either[AppError, Int] =
    input.trim.toIntOption match {
      case Some(value) if value > 0 => Right(value)
      case _                        =>
        Left(AppError.ValidationError(
          field = fieldName,
          expected = "positive integer",
          actual = input
        ))
    }

  def validateDateRange(start: LocalDate, end: LocalDate): Either[AppError, (LocalDate, LocalDate)] =
    if (end.isBefore(start)) {
      Left(AppError.ValidationError(
        field = "date range",
        expected = "end date on or after start date",
        actual = s"${start} -> ${end}"
      ))
    } else Right((start, end))

  def dayStart(date: LocalDate): Instant =
    date.atStartOfDay(ZoneOffset.UTC).toInstant

  def dayEnd(date: LocalDate): Instant =
    date.plusDays(1).atStartOfDay(ZoneOffset.UTC).minusSeconds(1).toInstant

  def parsePath(input: String): Path =
    Paths.get(input.trim)

  def requireData(readings: Seq[EnergyReading]): Either[AppError, Seq[EnergyReading]] =
    if (readings.isEmpty) Left(AppError.NotFoundError("loaded energy data")) else Right(readings)

  def sortByTimestamp(readings: Seq[EnergyReading]): Seq[EnergyReading] =
    readings.sortBy(_.timestamp)

  def latestPerSource(readings: Seq[EnergyReading]): Seq[EnergyReading] =
    readings
      .groupBy(_.source)
      .values
      .toSeq
      .flatMap(sourceReadings => sortByTimestamp(sourceReadings).lastOption)
      .sortBy(_.source.toString)

  def datasetSummary(readings: Seq[EnergyReading]): String =
    if (readings.isEmpty) {
      "No data loaded."
    } else {
      val sorted = sortByTimestamp(readings)
      val sources = sorted.map(_.source.toString).distinct.sorted.mkString(", ")
      val first = sorted.head
      val last = sorted.last
      val latest = latestPerSource(sorted).map(formatReading).mkString("\n")
      s"""Loaded readings: ${sorted.size}
Sources: ${sources}
Time range: ${first.timestamp} -> ${last.timestamp}
Latest by source:
${latest}"""
    }

  def formatReading(reading: EnergyReading): String =
    s"${reading.source} | ${reading.timestamp} | ${reading.value} ${reading.unit}"

  def formatAlert(alert: Alert): String =
    s"${alert.alertType} | ${alert.source} | ${alert.timestamp} | ${alert.message}"

  def formatStats(readings: Seq[EnergyReading]): String = {
    val values = readings.map(_.value)
    val mean = Statistics.mean(values).map(_.toString).getOrElse("N/A")
    val median = Statistics.median(values).map(_.toString).getOrElse("N/A")
    val mode = Statistics.mode(values).map(_.mkString(", ")).getOrElse("N/A")
    val range = Statistics.range(values).map(_.toString).getOrElse("N/A")
    val midrange = Statistics.midrange(values).map(_.toString).getOrElse("N/A")

    s"""Mean: ${mean}
Median: ${median}
Mode: ${mode}
Range: ${range}
Midrange: ${midrange}"""
  }

  def parsePeriod(input: String): Either[AppError, TimePeriod] =
    input.trim.toLowerCase match {
      case "1" | "hourly"  => Right(TimePeriod.Hourly)
      case "2" | "daily"   => Right(TimePeriod.Daily)
      case "3" | "weekly"  => Right(TimePeriod.Weekly)
      case "4" | "monthly" => Right(TimePeriod.Monthly)
      case other             =>
        Left(AppError.ValidationError(
          field = "period",
          expected = "1/2/3/4 or hourly/daily/weekly/monthly",
          actual = other
        ))
    }


  def formatControlState(state: PlantControlState): String =
    s"""Current control state:
Solar panel mode: ${state.solarMode}
Wind turbine mode: ${state.windMode}
Hydro plant mode: ${state.hydroMode}"""

  def parseSolarMode(input: String): Either[AppError, String] =
    input.trim.toLowerCase match {
      case "1" | "tracking" => Right("Tracking")
      case "2" | "fixed" => Right("Fixed")
      case other =>
        Left(AppError.ValidationError(
          field = "solar mode",
          expected = "1/2 or tracking/fixed",
          actual = other
        ))
    }

  def parseWindMode(input: String): Either[AppError, String] =
    input.trim.toLowerCase match {
      case "1" | "normal" => Right("Normal")
      case "2" | "maintenance" => Right("Maintenance")
      case other =>
        Left(AppError.ValidationError(
          field = "wind mode",
          expected = "1/2 or normal/maintenance",
          actual = other
        ))
    }

  def parseHydroMode(input: String): Either[AppError, String] =
    input.trim.toLowerCase match {
      case "1" | "active" => Right("Active")
      case "2" | "standby" => Right("Standby")
      case other =>
        Left(AppError.ValidationError(
          field = "hydro mode",
          expected = "1/2 or active/standby",
          actual = other
        ))
    }
}
