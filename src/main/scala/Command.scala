import java.time.LocalDate

sealed trait Command
object Command:
  case object ShowTasks extends Command
  case class AddTask(id: String, name: String, description: Option[String],
                     hours: Int, startDate: Option[LocalDate], deadline: Option[LocalDate],
                     priority: String, divisible: Boolean, minBlock: Int) extends Command
  case class EditTask(id: String, updates: TaskUpdates) extends Command
  case class DeleteTask(id: String) extends Command
  case class CancelTask(id: String) extends Command
  case class MarkProgress(id: String, delta: Int) extends Command

  case object ShowRoutines extends Command
  case class AddRoutine(name: String, days: Seq[String], startTime: String, endTime: String,
                        hours: Int, windowFrom: String, windowTo: String, minBlock: Int,
                        validFrom: Option[LocalDate], validTo: Option[LocalDate],
                        mandatory: Boolean) extends Command
  case class ToggleRoutine(name: String) extends Command

  case object ShowBusy extends Command
  case class AddBusy(name: String, date: LocalDate, startTime: String, endTime: String,
                     description: Option[String]) extends Command

  case class SetPeriod(start: LocalDate, end: LocalDate) extends Command
  case object BuildPlan extends Command
  case object RebuildPlan extends Command
  case class ShowDailyBudget(day: LocalDate) extends Command
  case class ViewDay(day: LocalDate) extends Command
  case class ViewWeek(start: LocalDate) extends Command
  case object ViewAll extends Command
  case class ViewTaskSchedule(id: String) extends Command

  case object ShowReserves extends Command
  case class SetDailyReserve(hours: Int) extends Command
  case class SetReserveBeforeDeadline(days: Int) extends Command
  case class ChooseMode(mode: String) extends Command

  case class MarkUnavailable(day: LocalDate) extends Command
  case object ShowOverload extends Command
  case class SaveReport(name: String) extends Command
  case object SaveState extends Command
  case object ReloadConfig extends Command
  case object ResetState extends Command
  case object Exit extends Command
