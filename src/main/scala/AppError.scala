import java.time.LocalDate

sealed trait AppError
object AppError:
  case class TaskNotFound(id: String) extends AppError
  case class TaskAlreadyExists(id: String) extends AppError
  case class RoutineNotFound(name: String) extends AppError
  case class InvalidHours(value: Int) extends AppError
  case class InvalidDateRange(start: LocalDate, deadline: LocalDate) extends AppError
  case class UnknownPriority(raw: String) extends AppError
  case class MinBlockTooLarge(minBlock: Int, remaining: Int) extends AppError
  case class RoutineOverlap(a: String, b: String, day: String) extends AppError
  case class ConfigValidationErrors(errors: List[String]) extends AppError
  case class StateValidationErrors(errors: List[String]) extends AppError
  case class IoError(message: String, cause: Option[Throwable] = None) extends AppError
  case class InvalidCommand(message: String) extends AppError
  case object PeriodNotSet extends AppError
  case object NoDaysToPlan extends AppError
  case class NegativeReserve(value: Int) extends AppError
  case class NegativeDeadlineReserve(value: Int) extends AppError
  case object ExitRequested extends AppError
