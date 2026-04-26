package reps.domain

import java.time.LocalDate
import java.time.format.{DateTimeFormatter, DateTimeParseException}
import scala.util.{Try, Success, Failure}

object Validation {

  private val dateFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern("dd/MM/yyyy")

  def parseDate(input: String): Either[AppError, LocalDate] = {
    Try(LocalDate.parse(input, dateFormatter)) match {
      case Success(date) => Right(date)
      case Failure(ex: DateTimeParseException) =>
        Left(AppError.ValidationError(
          field = "date",
          expected = "DD/MM/YYYY format (e.g., 24/04/2026)",
          actual = input
        ))
      case Failure(ex) =>
        Left(AppError.ValidationError(
          field = "date",
          expected = "DD/MM/YYYY format",
          actual = input
        ))
    }
  }

  def parseNumeric(input: String, fieldName: String = "value"): Either[AppError, Double] = {
    Try(input.toDouble) match {
      case Success(value) => Right(value)
      case Failure(_) =>
        Left(AppError.ParseError(
          input = input,
          targetType = "Double",
          reason = s"'$input' is not a valid numeric value for $fieldName"
        ))
    }
  }

  def validateNonNegative(value: Double, fieldName: String = "value"): Either[AppError, Double] = {
    if (value >= 0.0) Right(value)
    else Left(AppError.ValidationError(
      field = fieldName,
      expected = "non-negative number",
      actual = value.toString
    ))
  }
}
