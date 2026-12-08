
import Configs.{AppConfig, PlanningConfig, PrioritiesConfig, RoutineConfig}

import java.io.{File, PrintWriter}
import scala.util.{Failure, Success, Try}

object ConfigLoader:
  def load(path: String): Either[AppError, AppConfig] =
    val attempt: Try[AppConfig] = Try {
      val file = new File(path)
      if !file.exists() then
        val deflt = AppConfig.default
        save(deflt, path)
        deflt
      else
        val src = scala.io.Source.fromFile(file, "UTF-8")
        val text = try src.mkString finally src.close()
        val json = new JsonParser(text).parse()
        parseConfig(json)
    }
    attempt match
      case Success(v) => Right(v)
      case Failure(e) => Left(AppError.IoError(e.getMessage, Some(e)))

  private def save(cfg: AppConfig, path: String): Either[AppError, Unit] =
    Try {
      val w = new PrintWriter(path, "UTF-8")
      try w.println(jsonToString(configToJson(cfg)))
      finally w.close()
    } match
      case Success(_) => Right(())
      case Failure(e) => Left(AppError.IoError(e.getMessage, Some(e)))

  private def parseConfig(j: Json): AppConfig =
    val planning = jField(j, "planning")
    val priorities = jField(j, "priorities")
    val routines = jArr(jField(j, "defaultRoutines")).map(parseRoutine)
    AppConfig(
      logFile = jStr(jField(j, "logFile")),
      stateFile = jStr(jField(j, "stateFile")),
      reportDirectory = jStr(jField(j, "reportDirectory")),
      defaultPlanningMode = jStr(jField(j, "defaultPlanningMode")),
      planning = PlanningConfig(
        dayStart = jStr(jField(planning, "dayStart")),
        dayEnd = jStr(jField(planning, "dayEnd")),
        maximumTaskHoursPerDay = jInt(jField(planning, "maximumTaskHoursPerDay")),
        minimumTaskBlockMinutes = jInt(jField(planning, "minimumTaskBlockMinutes")),
        maximumTaskBlockMinutes = jInt(jField(planning, "maximumTaskBlockMinutes")),
        breakAfterMinutes = jInt(jField(planning, "breakAfterMinutes")),
        breakDurationMinutes = jInt(jField(planning, "breakDurationMinutes")),
        dailyReserveMinutes = jInt(jField(planning, "dailyReserveMinutes")),
        deadlineReserveDays = jInt(jField(planning, "deadlineReserveDays"))),
      priorities = PrioritiesConfig(
        low = jInt(jField(priorities, "low")),
        normal = jInt(jField(priorities, "normal")),
        high = jInt(jField(priorities, "high")),
        critical = jInt(jField(priorities, "critical"))),
      defaultRoutines = routines)

  private def parseRoutine(j: Json): RoutineConfig =
    RoutineConfig(
      name = jStr(jField(j, "name")),
      days = jArr(jField(j, "days")).map(jStr),
      start = jStrOpt(jField(j, "start")).getOrElse(""),
      end = jStrOpt(jField(j, "end")).getOrElse(""),
      durationMinutes = jOptField(j, "durationMinutes").map(jInt).getOrElse(0),
      allowedFrom = jStrOpt(jField(j, "allowedFrom")).getOrElse(""),
      allowedTo = jStrOpt(jField(j, "allowedTo")).getOrElse(""),
      minimumBlockMinutes = jOptField(j, "minimumBlockMinutes").map(jInt).getOrElse(0))

  def configToJson(c: AppConfig): Json =
    JObj(Map(
      "logFile" -> JStr(c.logFile),
      "stateFile" -> JStr(c.stateFile),
      "reportDirectory" -> JStr(c.reportDirectory),
      "defaultPlanningMode" -> JStr(c.defaultPlanningMode),
      "planning" -> JObj(Map(
        "dayStart" -> JStr(c.planning.dayStart),
        "dayEnd" -> JStr(c.planning.dayEnd),
        "maximumTaskHoursPerDay" -> JNum(c.planning.maximumTaskHoursPerDay),
        "minimumTaskBlockMinutes" -> JNum(c.planning.minimumTaskBlockMinutes),
        "maximumTaskBlockMinutes" -> JNum(c.planning.maximumTaskBlockMinutes),
        "breakAfterMinutes" -> JNum(c.planning.breakAfterMinutes),
        "breakDurationMinutes" -> JNum(c.planning.breakDurationMinutes),
        "dailyReserveMinutes" -> JNum(c.planning.dailyReserveMinutes),
        "deadlineReserveDays" -> JNum(c.planning.deadlineReserveDays))),
      "priorities" -> JObj(Map(
        "low" -> JNum(c.priorities.low),
        "normal" -> JNum(c.priorities.normal),
        "high" -> JNum(c.priorities.high),
        "critical" -> JNum(c.priorities.critical))),
      "defaultRoutines" -> JArr(c.defaultRoutines.map(r => JObj(Map(
        "name" -> JStr(r.name),
        "days" -> JArr(r.days.map(JStr(_)).toList),
        "start" -> JStr(r.start),
        "end" -> JStr(r.end),
        "durationMinutes" -> JNum(r.durationMinutes),
        "allowedFrom" -> JStr(r.allowedFrom),
        "allowedTo" -> JStr(r.allowedTo),
        "minimumBlockMinutes" -> JNum(r.minimumBlockMinutes))): Json).toList)
    ))
