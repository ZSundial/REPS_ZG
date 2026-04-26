package reps.domain

sealed trait AppError {
  def message: String
}

object AppError {
  case class ValidationError(field: String, expected: String, actual: String) extends AppError {
    def message: String = s"Validation failed for '$field': expected $expected, but got '$actual'"
  }

  case class ParseError(input: String, targetType: String, reason: String) extends AppError {
    def message: String = s"Failed to parse '$input' as $targetType: $reason"
  }

  case class FileError(filePath: String, operation: String, reason: String) extends AppError {
    def message: String = s"File $operation failed for '$filePath': $reason"
  }

  case class ApiError(endpoint: String, reason: String) extends AppError {
    def message: String = s"API request to '$endpoint' failed: $reason"
  }

  case class NotFoundError(description: String) extends AppError {
    def message: String = s"No available data for $description"
  }
}
