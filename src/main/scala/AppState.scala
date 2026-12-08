import Configs.AppConfig

import java.time.LocalDate
import scala.collection.mutable

class AppState:
  var config: AppConfig = AppConfig.default
  val tasks = mutable.ArrayBuffer[Task]()
  val routines = mutable.ArrayBuffer[Routine]()
  val busy = mutable.ArrayBuffer[BusyInterval]()
  val unavailableDays = mutable.Set[LocalDate]()
  var periodStart: Option[LocalDate] = None
  var periodEnd: Option[LocalDate] = None
  val plan = mutable.LinkedHashMap[LocalDate, mutable.ArrayBuffer[String]]()
  val scheduled = mutable.LinkedHashMap[LocalDate, mutable.ArrayBuffer[TaskBlock]]()
  val unplaced = mutable.ArrayBuffer[String]()
  val unplacedInfo = mutable.ArrayBuffer[UnplacedInfo]()
  var dailyReserveHours: Int = 1
  var reserveBeforeDeadlineDays: Int = 0
  var planMode: String = PlanMode.Early
  var nextTaskNumber: Int = 1
