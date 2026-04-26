package reps.analysis

import java.time.{Instant, LocalDate, ZoneOffset, DayOfWeek}
import java.time.temporal.{ChronoUnit, TemporalAdjusters}
import scala.annotation.tailrec

import reps.domain.{AppError, EnergyReading, TimePeriod}

object Filters {

  private def bucketStart(period: TimePeriod, instant: Instant): Instant = {
    period match {
      case TimePeriod.Hourly =>
        instant.truncatedTo(ChronoUnit.HOURS)
      case TimePeriod.Daily =>
        instant.atZone(ZoneOffset.UTC).toLocalDate
          .atStartOfDay(ZoneOffset.UTC).toInstant
      case TimePeriod.Weekly =>
        val ld: LocalDate = instant.atZone(ZoneOffset.UTC).toLocalDate
        ld.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.MONDAY))
          .atStartOfDay(ZoneOffset.UTC).toInstant
      case TimePeriod.Monthly =>
        val ld: LocalDate = instant.atZone(ZoneOffset.UTC).toLocalDate
        ld.withDayOfMonth(1).atStartOfDay(ZoneOffset.UTC).toInstant
    }
  }

  @tailrec
  private def groupByWalker(xs: Seq[EnergyReading],
                            period: TimePeriod,
                            acc: Map[Instant, Seq[EnergyReading]]): Map[Instant, Seq[EnergyReading]] = {
    xs match {
      case Seq() => acc
      case h +: t =>
        val key    = bucketStart(period, h.timestamp)
        val bucket = acc.getOrElse(key, Seq.empty[EnergyReading]) :+ h
        groupByWalker(t, period, acc.updated(key, bucket))
    }
  }

  def filterBy(period: TimePeriod)
              (anchor: LocalDate)
              (data: Seq[EnergyReading]): Either[AppError, Seq[EnergyReading]] = {
    period match {
      case TimePeriod.Hourly =>
        Left(AppError.ValidationError(
          field    = "period",
          expected = "Daily, Weekly, or Monthly (Hourly requires a timestamp, not a date)",
          actual   = "Hourly"
        ))
      case _ =>
        val anchorInstant: Instant = anchor.atStartOfDay(ZoneOffset.UTC).toInstant
        val target: Instant        = bucketStart(period, anchorInstant)
        Right(data.filter(r => bucketStart(period, r.timestamp) == target))
    }
  }

  def groupBy(period: TimePeriod)
             (data: Seq[EnergyReading]): Map[Instant, Seq[EnergyReading]] = {
    groupByWalker(data, period, Map.empty)
  }

  def searchByDate(date: LocalDate)
                  (data: Seq[EnergyReading]): Seq[EnergyReading] = {
    filterBy(TimePeriod.Daily)(date)(data).getOrElse(Seq.empty)
  }
}
