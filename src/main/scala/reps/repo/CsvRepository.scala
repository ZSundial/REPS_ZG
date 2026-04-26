package reps.repo

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.annotation.tailrec
import scala.util.{Failure, Success, Try, Using}

import com.github.tototoshi.csv.*

import reps.domain.{AppError, EnergyReading, EnergySource}

object CsvRepository {

  private val Header: List[String] = List("source", "timestamp", "value", "unit")

  private def encodeRow(r: EnergyReading): List[String] =
    List(r.source.toString, r.timestamp.toString, r.value.toString, r.unit)

  /**
   * Writes a sequence of EnergyReading rows to a CSV file at `path`.
   *
   * The file is overwritten on every call: header row first, then data
   * rows. Missing parent directories are auto-created. The CSVWriter is
   * scoped via `Using`; any underlying I/O failure (or directory-creation
   * failure) is converted to `Left(AppError.FileError)` — no exceptions
   * leak to the caller.
   *
   * @param readings Sequence of readings to persist (may be empty —
   *                 produces a header-only file)
   * @param path     Destination file path (e.g., Paths.get("data", "solar.csv"))
   * @return Right(()) on success; Left(AppError.FileError) on failure
   */
  def write(readings: Seq[EnergyReading], path: Path): Either[AppError, Unit] = {
    val ensureParent: Either[AppError, Unit] =
      Try {
        Option(path.getParent).foreach(p => Files.createDirectories(p))
        ()
      } match {
        case Success(_)  => Right(())
        case Failure(ex) =>
          Left(AppError.FileError(
            filePath  = path.toString,
            operation = "write",
            reason    = s"could not create parent directory: ${ex.getMessage}"
          ))
      }

    ensureParent.flatMap { _ =>
      Using(CSVWriter.open(path.toFile)) { writer =>
        writer.writeRow(Header)
        writer.writeAll(readings.map(encodeRow).toList)
      } match {
        case Success(_)  => Right(())
        case Failure(ex) =>
          Left(AppError.FileError(
            filePath  = path.toString,
            operation = "write",
            reason    = ex.getMessage
          ))
      }
    }
  }

  /**
   * Decodes a CSV cell into an EnergySource.
   *
   * Strict, exhaustive match on the canonical case-object names. There is
   * no tolerant lowercase fallback — this preserves the round-trip contract
   * with `encodeRow`.
   */
  private def decodeSource(s: String): Either[AppError, EnergySource] = s match {
    case "Solar" => Right(EnergySource.Solar)
    case "Wind"  => Right(EnergySource.Wind)
    case "Hydro" => Right(EnergySource.Hydro)
    case other   =>
      Left(AppError.ParseError(
        input      = other,
        targetType = "EnergySource",
        reason     = "expected one of: Solar, Wind, Hydro"
      ))
  }

  /**
   * Decodes one CSV row into an EnergyReading.
   *
   * Expects four columns: source, timestamp, value, unit. The timestamp is
   * parsed via `Instant.parse` (ISO-8601 UTC); the value via `toDoubleOption`.
   * Returns the first encountered Left and never produces a partial reading.
   *
   * @param row    The four cells of one CSV data row
   * @param lineNo 1-indexed file line number including the header (header is
   *               line 1; first data row is line 2) — used in error messages
   */
  private def decodeRow(row: List[String], lineNo: Int): Either[AppError, EnergyReading] = {
    if (row.size != 4) {
      Left(AppError.ParseError(
        input      = row.mkString(","),
        targetType = "EnergyReading",
        reason     = s"line $lineNo: expected 4 columns (source,timestamp,value,unit), got ${row.size}"
      ))
    } else {
      val sourceCell    = row(0)
      val timestampCell = row(1)
      val valueCell     = row(2)
      val unitCell      = row(3)

      decodeSource(sourceCell).flatMap { src =>
        Try(Instant.parse(timestampCell)) match {
          case Failure(ex) =>
            Left(AppError.ParseError(
              input      = timestampCell,
              targetType = "Instant",
              reason     = s"line $lineNo: ${ex.getMessage}"
            ))
          case Success(ts) =>
            valueCell.toDoubleOption match {
              case None =>
                Left(AppError.ParseError(
                  input      = valueCell,
                  targetType = "Double",
                  reason     = s"line $lineNo: could not parse '$valueCell' as Double in column 3"
                ))
              case Some(v) =>
                Right(EnergyReading(src, ts, v, unitCell))
            }
        }
      }
    }
  }

  /**
   * Tail-recursive walker that decodes a list of CSV data rows into a
   * Seq[EnergyReading]. Fails fast: the first Left short-circuits the walk.
   *
   * @param rows   Remaining unparsed data rows (header already stripped)
   * @param lineNo 1-indexed file line number for the head of `rows`
   * @param acc    Accumulator of successfully decoded readings
   */
  @tailrec
  private def decodeRows(rows: List[List[String]],
                         lineNo: Int,
                         acc: Vector[EnergyReading]): Either[AppError, Seq[EnergyReading]] = {
    rows match {
      case Nil => Right(acc.toSeq)
      case h :: t =>
        decodeRow(h, lineNo) match {
          case Left(err)      => Left(err)
          case Right(reading) => decodeRows(t, lineNo + 1, acc :+ reading)
        }
    }
  }

  /**
   * Reads a CSV file at `path` and decodes it into a Seq[EnergyReading].
   *
   * Five-branch result:
   *   - Missing file       -> Left(FileError, reason = "file does not exist")
   *                           — no handle opened.
   *   - Zero-byte file     -> Left(ParseError, reason = "missing header").
   *   - Header mismatch    -> Left(ParseError, reason = "expected ...").
   *   - Header only        -> Right(Seq.empty). Mapping an empty result to a
   *                           user-facing "no data" message is a CLI concern.
   *   - First malformed row -> Left(ParseError); no partial Seq is returned.
   *
   * The reader is eager — `CSVReader.all()` materializes all rows. Course-
   * scale data fits comfortably in memory; streaming is not needed.
   *
   * @param path Source CSV file path
   * @return Right(Seq) of decoded readings (possibly empty);
   *         Left(AppError) on filesystem or parse failure
   */
  def read(path: Path): Either[AppError, Seq[EnergyReading]] = {
    if (!Files.exists(path)) {
      Left(AppError.FileError(
        filePath  = path.toString,
        operation = "read",
        reason    = "file does not exist"
      ))
    } else {
      Using(CSVReader.open(path.toFile)) { reader =>
        reader.all() match {
          case Nil =>
            Left(AppError.ParseError(
              input      = "",
              targetType = "CSV header",
              reason     = "missing header"
            ))
          case header :: dataRows =>
            if (header != Header) {
              Left(AppError.ParseError(
                input      = header.mkString(","),
                targetType = "CSV header",
                reason     = "expected source,timestamp,value,unit"
              ))
            } else {
              decodeRows(dataRows, lineNo = 2, acc = Vector.empty)
            }
        }
      } match {
        case Success(either) => either
        case Failure(ex)     =>
          Left(AppError.FileError(
            filePath  = path.toString,
            operation = "read",
            reason    = ex.getMessage
          ))
      }
    }
  }
}
