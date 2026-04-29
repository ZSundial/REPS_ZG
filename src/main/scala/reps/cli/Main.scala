// Group members:
// Zhiyu Wang
// Zeyu Li
// Deyao Sun

package reps.cli

import scala.annotation.tailrec
import scala.io.StdIn.readLine

import reps.alerts.AlertEngine
import reps.analysis.{Filters, Sorting, Statistics}
import reps.api.FingridClient
import reps.domain.{AppError, EnergyReading, PlantControlState}
import reps.domain.Validation
import reps.repo.CsvRepository

@main def repsCli(): Unit =
  Main.start()

object Main {

  def start(): Unit =
    loop(Seq.empty, PlantControlState())

  @tailrec
  private def loop(currentData: Seq[EnergyReading], controlState: PlantControlState): Unit = {
    println(
      """
        |Renewable Energy Plant System
        |1. Fetch data from Fingrid
        |2. Load data from CSV
        |3. Save current data to CSV
        |4. Show current dataset summary
        |5. Statistics and analysis
        |6. Run alerts
        |7. Show current control state
        |8. Control plant
        |0. Exit
        |""".stripMargin
    )

    Option(readLine()).map(_.trim).getOrElse("0") match {
      case "1" => loop(fetchData(), controlState)
      case "2" => loop(loadCsv(), controlState)
      case "3" =>
        saveCsv(currentData)
        loop(currentData, controlState)
      case "4" =>
        println(CliHelpers.datasetSummary(currentData))
        loop(currentData, controlState)
      case "5" =>
        runAnalysis(currentData)
        loop(currentData, controlState)
      case "6" =>
        runAlerts(currentData)
        loop(currentData, controlState)
      case "7" =>
        println(CliHelpers.formatControlState(controlState))
        loop(currentData, controlState)
      case "8" =>
        val updatedState = runControl(controlState)
        loop(currentData, updatedState)
      case "0" =>
        println("Goodbye.")
      case _ =>
        println("Invalid menu option.")
        loop(currentData, controlState)
    }
  }

  private def fetchData(): Seq[EnergyReading] = {
    println("Source: 1=Solar, 2=Wind, 3=Hydro")
    val sourceInput = readLine().trim
    val startInput = readLine("Start date (DD/MM/YYYY): ")
    val endInput = readLine("End date (DD/MM/YYYY): ")

    val result = for {
      source <- CliHelpers.parseEnergySource(sourceInput)
      start <- Validation.parseDate(startInput)
      end <- Validation.parseDate(endInput)
      range <- CliHelpers.validateDateRange(start, end)
      readings <- FingridClient.fetch(source, CliHelpers.dayStart(range._1), CliHelpers.dayEnd(range._2))
    } yield Sorting.sortByField(_.timestamp)(readings)

    result match {
      case Right(readings) =>
        println(CliHelpers.datasetSummary(readings))
        readings
      case Left(error) =>
        println(error.message)
        Seq.empty
    }
  }

  private def loadCsv(): Seq[EnergyReading] = {
    val path = CliHelpers.parsePath(readLine("CSV path: "))
    CsvRepository.read(path) match {
      case Right(readings) =>
        val sorted = Sorting.sortByField(_.timestamp)(readings)
        println(CliHelpers.datasetSummary(sorted))
        sorted
      case Left(error) =>
        println(error.message)
        Seq.empty
    }
  }

  private def saveCsv(currentData: Seq[EnergyReading]): Unit =
    CliHelpers.requireData(currentData) match {
      case Left(error) =>
        println(error.message)
      case Right(readings) =>
        val path = CliHelpers.parsePath(readLine("Save CSV path: "))
        CsvRepository.write(readings, path) match {
          case Right(_) =>
            println(s"Saved to ${path}")
          case Left(error) =>
            println(error.message)
        }
    }

  private def runAnalysis(currentData: Seq[EnergyReading]): Unit =
    CliHelpers.requireData(currentData) match {
      case Left(error) =>
        println(error.message)

      case Right(readings) =>
        println(
          """
            |5.1 Statistics
            |5.2 Search by date
            |5.3 Group by period averages
            |5.4 Sort data
            |Choose an analysis option:
            |""".stripMargin
        )

        readLine().trim match {
          case "5.1" =>
            println(CliHelpers.formatStats(readings))

          case "5.2" =>
            Validation.parseDate(readLine("Date (DD/MM/YYYY): ")) match {
              case Right(date) =>
                val matches = Filters.searchByDate(date)(readings)
                if (matches.isEmpty) println("No available data for the selected date")
                else println(matches.map(CliHelpers.formatReading).mkString("\n"))
              case Left(error) =>
                println(error.message)
            }

          case "5.3" =>
            println("Period: 1=Hourly, 2=Daily, 3=Weekly, 4=Monthly")
            CliHelpers.parsePeriod(readLine().trim) match {
              case Right(period) =>
                val grouped = Filters.groupBy(period)(readings).toSeq.sortBy(_._1)
                val lines = grouped.map { case (instant, bucket) =>
                  val avg = Statistics.mean(bucket.map(_.value)).map(_.toString).getOrElse("N/A")
                  s"${instant} | count=${bucket.size} | mean=${avg}"
                }
                println(lines.mkString("\n"))
              case Left(error) =>
                println(error.message)
            }

          case "5.4" =>
            println("Sort field: 1=timestamp, 2=value")
            val field = readLine().trim
            println("Direction: 1=ascending, 2=descending")
            val direction = readLine().trim
            val sorted = (field, direction) match {
              case ("1", "1") => Sorting.sortByField(_.timestamp)(readings)
              case ("1", "2") => Sorting.sortByField(_.timestamp)(readings)(using Ordering[java.time.Instant].reverse)
              case ("2", "1") => Sorting.sortByField(_.value)(readings)
              case ("2", "2") => Sorting.sortByField(_.value)(readings)(using Ordering[Double].reverse)
              case _ =>
                println("Invalid sort option.")
                readings
            }
            println(sorted.map(CliHelpers.formatReading).mkString("\n"))

          case _ =>
            println("Invalid analysis option.")
        }
    }

  private def runAlerts(currentData: Seq[EnergyReading]): Unit =
    CliHelpers.requireData(currentData) match {
      case Left(error) =>
        println(error.message)

      case Right(readings) =>
        val result = for {
          threshold <- Validation.parseNumeric(readLine("Low-output threshold: "), "threshold")
          _ <- Validation.validateNonNegative(threshold, "threshold")
          stuckWindow <- CliHelpers.parsePositiveInt(readLine("Stuck-value window: "), "stuckWindow")
        } yield AlertEngine.detectAll(threshold, stuckWindow)(readings)

        result match {
          case Right(alerts) =>
            if (alerts.isEmpty) println("No alerts detected.")
            else println(alerts.map(CliHelpers.formatAlert).mkString("\n"))
          case Left(error) =>
            println(error.message)
        }
    }

  private def runControl(currentState: PlantControlState): PlantControlState = {
    println(
      """
        |Control plant
        |1. Set solar panel mode
        |2. Set wind turbine mode
        |3. Set hydro plant mode
        |4. Show current control state
        |Choose a control option:
        |""".stripMargin
    )

    readLine().trim match {
      case "1" =>
        println("Solar mode: 1=Tracking, 2=Fixed")
        CliHelpers.parseSolarMode(readLine().trim) match {
          case Right(mode) =>
            val updated = currentState.copy(solarMode = mode)
            println(s"Solar mode updated to ${mode}")
            updated
          case Left(error) =>
            println(error.message)
            currentState
        }

      case "2" =>
        println("Wind mode: 1=Normal, 2=Maintenance")
        CliHelpers.parseWindMode(readLine().trim) match {
          case Right(mode) =>
            val updated = currentState.copy(windMode = mode)
            println(s"Wind mode updated to ${mode}")
            updated
          case Left(error) =>
            println(error.message)
            currentState
        }

      case "3" =>
        println("Hydro mode: 1=Active, 2=Standby")
        CliHelpers.parseHydroMode(readLine().trim) match {
          case Right(mode) =>
            val updated = currentState.copy(hydroMode = mode)
            println(s"Hydro mode updated to ${mode}")
            updated
          case Left(error) =>
            println(error.message)
            currentState
        }

      case "4" =>
        println(CliHelpers.formatControlState(currentState))
        currentState

      case _ =>
        println("Invalid control option.")
        currentState
    }
  }
}