package reps.api

import java.time.Instant
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try, Using}

import io.circe.Decoder
import io.circe.generic.semiauto.deriveDecoder
import sttp.client4.*
import sttp.client4.circe.*
import sttp.model.Uri

import reps.domain.{AppError, EnergyReading, EnergySource}

object FingridClient {

  private val ConnectionTimeout: FiniteDuration = 30.seconds

  private val ReadTimeout: FiniteDuration = 30.seconds
  private val MaxPageSize: Int = 20000
  private val BaseUri: Uri = uri"https://data.fingrid.fi/api/data"
  private val ApiKeyEnvVar: String = "FINGRID_API_KEY"

  private def datasetIdFor(source: EnergySource): Int = source match {
    case EnergySource.Solar => 247
    case EnergySource.Wind  => 75
    case EnergySource.Hydro => 191
  }

  private def unitFor(source: EnergySource): String = source match {
    case EnergySource.Solar => "MWh/h"
    case EnergySource.Wind  => "MW"
    case EnergySource.Hydro => "MW"
  }

  private given instantDecoder: Decoder[Instant] =
    Decoder.decodeString.emapTry(s => Try(Instant.parse(s)))

  /** One row from a Fingrid TimeseriesData response. */
  private case class FingridDataPoint(
    datasetId: Int,
    startTime: Instant,
    endTime:   Instant,
    value:     Double
  )
  private given Decoder[FingridDataPoint] = deriveDecoder

  /**
   * Top-level Fingrid response wrapper. circe ignores extra JSON fields by
   * default, so the wire payload's `pagination` object is silently dropped.
   * Single-page fetch means lastPage / nextPage / etc. are not consumed.
   */
  private case class FingridDataResponse(data: List[FingridDataPoint])
  private given Decoder[FingridDataResponse] = deriveDecoder

  // --- Pure helpers --------------------------------------------------------

  /**
   * Tail-recursive walker — lifts FingridDataPoint rows into EnergyReading.
   * Empty input naturally produces Right(Seq.empty).
   *
   * The walker has no per-row failure mode (all four FingridDataPoint
   * fields are typed by circe). The Either return type is retained for
   * symmetry with the CSV reader and to absorb future row-level
   * validation without an API change.
   *
   * @param source The EnergySource the readings belong to (carried through unchanged)
   * @param unit   The unit string from unitFor(source)
   * @param rows   Remaining unprocessed FingridDataPoint rows
   * @param acc    Vector accumulator of decoded EnergyReading rows
   */
  @tailrec
  private def toEnergyReadings(
    source: EnergySource,
    unit:   String,
    rows:   List[FingridDataPoint],
    acc:    Vector[EnergyReading] = Vector.empty
  ): Either[AppError, Seq[EnergyReading]] = rows match {
    case Nil    => Right(acc.toSeq)
    case h :: t =>
      toEnergyReadings(
        source,
        unit,
        t,
        acc :+ EnergyReading(source, h.startTime, h.value, unit)
      )
  }

  /**
   * Truncate a string to `max` characters with an ellipsis suffix.
   * Used to bound HTTP-body excerpts in error messages so AppError.reason
   * fields don't carry full response bodies.
   */
  private def truncate(s: String, max: Int): String =
    if (s.length <= max) s else s.take(max) + "...(truncated)"

  /**
   * Build the Fingrid /data request URI for a single dataset window.
   * Uses sttp's `uri"..."` interpolator, which handles URL encoding of
   * the ISO-8601 timestamps.
   */
  private def buildUri(datasetId: Int, start: Instant, end: Instant): Uri = {
    val startStr = start.toString
    val endStr   = end.toString
    uri"$BaseUri?datasets=$datasetId&startTime=$startStr&endTime=$endStr&pageSize=$MaxPageSize"
  }

  // --- Public surface ------------------------------------------------------

  /**
   * Fetch a time-bounded slice of one dataset and lift it into the
   * EnergyReading domain model.
   *
   * The single public entry point. The EnergySource picks the dataset
   * internally — there are no per-source convenience wrappers. Empty
   * data arrays return Right(Seq.empty); only structural problems
   * (network, status, JSON, missing env var) produce Left.
   *
   * @param source EnergySource — picks dataset and unit
   * @param start  Inclusive window start (UTC Instant; sent as ISO-8601 via Instant.toString)
   * @param end    Inclusive window end (UTC Instant)
   * @return Right(Seq[EnergyReading]) on 200 OK + decoded body (empty Seq for empty data array);
   *         Left(AppError.ApiError) on missing environment variable / network / non-2xx;
   *         Left(AppError.ParseError) on JSON shape failure
   */
  def fetch(
    source: EnergySource,
    start:  Instant,
    end:    Instant
  ): Either[AppError, Seq[EnergyReading]] = {
    val datasetId = datasetIdFor(source)
    val unit      = unitFor(source)
    val uri       = buildUri(datasetId, start, end)

    // Read the environment variable on every call so callers can set it
    // mid-session without restarting the JVM.
    sys.env.get(ApiKeyEnvVar) match {
      case None =>
        Left(AppError.ApiError(
          endpoint = uri.toString,
          reason   = "FINGRID_API_KEY environment variable not set"
        ))

      case Some(apiKey) =>
        val outcome: Try[Response[Either[ResponseException[String], FingridDataResponse]]] =
          Using(DefaultSyncBackend(BackendOptions.connectionTimeout(ConnectionTimeout))) { backend =>
            val req = basicRequest
              .get(uri)
              .readTimeout(ReadTimeout)
              .response(asJson[FingridDataResponse])
              .header("x-api-key", apiKey)
            req.send(backend)
          }

        outcome match {
          case Failure(ex) =>
            Left(AppError.ApiError(
              endpoint = uri.toString,
              reason   = ex.getMessage
            ))

          case Success(response) => response.body match {
            case Right(decoded) =>
              toEnergyReadings(source, unit, decoded.data)

            case Left(rh: ResponseException.UnexpectedStatusCode[String]) =>
              Left(AppError.ApiError(
                endpoint = uri.toString,
                reason   = s"HTTP ${rh.response.code.code}: ${truncate(rh.body, 200)}"
              ))

            case Left(de: ResponseException.DeserializationException) =>
              Left(AppError.ParseError(
                input      = truncate(de.body, 200),
                targetType = "FingridDataResponse",
                reason     = de.cause.getMessage
              ))
          }
        }
    }
  }
}
