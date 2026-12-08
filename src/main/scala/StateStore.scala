import java.io.{File, PrintWriter}
import java.time.LocalDate
import scala.collection.mutable
import scala.util.{Failure, Success, Try}

object StateStore:
  def save(s: AppState, path: String): Either[AppError, Unit] =
    Try {
      val json = JObj(Map(
        "tasks" -> JArr(s.tasks.map(taskToJson).toList),
        "routines" -> JArr(s.routines.map(routineToJson).toList),
        "busy" -> JArr(s.busy.map(busyToJson).toList),
        "unavailableDays" -> JArr(s.unavailableDays.toList.map(d => JStr(d.toString))),
        "periodStart" -> s.periodStart.map(d => JStr(d.toString)).getOrElse(JNull),
        "periodEnd" -> s.periodEnd.map(d => JStr(d.toString)).getOrElse(JNull),
        "plan" -> JObj(s.plan.map { case (k, v) =>
          k.toString -> (JArr(v.toList.map(JStr(_))): Json)
        }.toMap),
        "scheduled" -> JObj(s.scheduled.map { case (k, v) =>
          k.toString -> (JArr(v.toList.map(blockToJson)): Json)
        }.toMap),
        "unplaced" -> JArr(s.unplaced.toList.map(JStr(_))),
        "unplacedInfo" -> JArr(s.unplacedInfo.toList.map(unplacedToJson)),
        "dailyReserveHours" -> JNum(s.dailyReserveHours),
        "reserveBeforeDeadlineDays" -> JNum(s.reserveBeforeDeadlineDays),
        "planMode" -> JStr(s.planMode),
        "nextTaskNumber" -> JNum(s.nextTaskNumber)
      ))
      val w = new PrintWriter(path, "UTF-8")
      try w.println(jsonToString(json))
      finally w.close()
    } match
      case Success(_) => Right(())
      case Failure(e) => Left(AppError.IoError(e.getMessage, Some(e)))

  def load(s: AppState, path: String): Either[AppError, Unit] =
    val file = new File(path)
    if !file.exists() then Right(())
    else
      val attempt: Try[Unit] = Try {
        val src = scala.io.Source.fromFile(file, "UTF-8")
        val text = try src.mkString finally src.close()
        val json = new JsonParser(text).parse()
        applyState(s, json)
      }
      attempt match
        case Success(_) => Right(())
        case Failure(e) => Left(AppError.IoError(e.getMessage, Some(e)))

  private def taskToJson(t: Task): Json = JObj(Map(
    "id" -> JStr(t.id),
    "name" -> JStr(t.name),
    "description" -> t.description.map(JStr(_)).getOrElse(JNull),
    "hours" -> JNum(t.hours),
    "done" -> JNum(t.done),
    "startDate" -> t.startDate.map(d => JStr(d.toString)).getOrElse(JNull),
    "deadline" -> t.deadline.map(d => JStr(d.toString)).getOrElse(JNull),
    "priority" -> JStr(t.priority),
    "divisible" -> JBool(t.divisible),
    "minBlock" -> JNum(t.minBlock),
    "state" -> JStr(t.state),
    "createdAt" -> JNum(t.createdAt)))

  private def routineToJson(r: Routine): Json = JObj(Map(
    "name" -> JStr(r.name),
    "daysOfWeek" -> JArr(r.daysOfWeek.map(JStr(_)).toList),
    "startTime" -> JStr(r.startTime),
    "endTime" -> JStr(r.endTime),
    "hours" -> JNum(r.hours),
    "validFrom" -> r.validFrom.map(d => JStr(d.toString)).getOrElse(JNull),
    "validTo" -> r.validTo.map(d => JStr(d.toString)).getOrElse(JNull),
    "mandatory" -> JBool(r.mandatory),
    "enabled" -> JBool(r.enabled),
    "windowFrom" -> JStr(r.windowFrom),
    "windowTo" -> JStr(r.windowTo),
    "minBlock" -> JNum(r.minBlock)))

  private def busyToJson(b: BusyInterval): Json = JObj(Map(
    "name" -> JStr(b.name),
    "date" -> JStr(b.date.toString),
    "startTime" -> JStr(b.startTime),
    "endTime" -> JStr(b.endTime),
    "description" -> b.description.map(JStr(_)).getOrElse(JNull)))

  private def blockToJson(b: TaskBlock): Json = JObj(Map(
    "taskId" -> JStr(b.taskId),
    "taskName" -> JStr(b.taskName),
    "startMin" -> JNum(b.startMin),
    "endMin" -> JNum(b.endMin)))

  private def unplacedToJson(u: UnplacedInfo): Json = JObj(Map(
    "taskId" -> JStr(u.taskId),
    "taskName" -> JStr(u.taskName),
    "remainingHours" -> JNum(u.remainingHours),
    "deadline" -> u.deadline.map(d => JStr(d.toString)).getOrElse(JNull),
    "availableHours" -> JNum(u.availableHours),
    "deficitHours" -> JNum(u.deficitHours),
    "reason" -> JStr(u.reason)))

  private def applyState(s: AppState, j: Json): Unit =
    s.tasks.clear()
    for t <- jArr(jField(j, "tasks")) do
      s.tasks += Task(
        id = jStr(jField(t, "id")),
        name = jStr(jField(t, "name")),
        description = jStrOpt(jField(t, "description")),
        hours = jInt(jField(t, "hours")),
        done = jInt(jField(t, "done")),
        startDate = jDate(jField(t, "startDate")),
        deadline = jDate(jField(t, "deadline")),
        priority = jStr(jField(t, "priority")),
        divisible = jBool(jField(t, "divisible")),
        minBlock = jInt(jField(t, "minBlock")),
        state = jStr(jField(t, "state")),
        createdAt = jOptField(t, "createdAt").map(jInt).getOrElse(0))
    s.routines.clear()
    for r <- jArr(jField(j, "routines")) do
      s.routines += Routine(
        name = jStr(jField(r, "name")),
        daysOfWeek = jArr(jField(r, "daysOfWeek")).map(jStr),
        startTime = jStr(jField(r, "startTime")),
        endTime = jStr(jField(r, "endTime")),
        hours = jInt(jField(r, "hours")),
        validFrom = jDate(jField(r, "validFrom")),
        validTo = jDate(jField(r, "validTo")),
        mandatory = jBool(jField(r, "mandatory")),
        enabled = jBool(jField(r, "enabled")),
        windowFrom = jStr(jField(r, "windowFrom")),
        windowTo = jStr(jField(r, "windowTo")),
        minBlock = jInt(jField(r, "minBlock")))
    s.busy.clear()
    for b <- jArr(jField(j, "busy")) do
      s.busy += BusyInterval(
        name = jStr(jField(b, "name")),
        date = parseDate(jStr(jField(b, "date"))).getOrElse(LocalDate.now()),
        startTime = jStr(jField(b, "startTime")),
        endTime = jStr(jField(b, "endTime")),
        description = jStrOpt(jField(b, "description")))
    s.unavailableDays.clear()
    for d <- jArr(jField(j, "unavailableDays")) do
      parseDate(jStr(d)).foreach(s.unavailableDays += _)
    s.periodStart = jDate(jField(j, "periodStart"))
    s.periodEnd = jDate(jField(j, "periodEnd"))
    s.plan.clear()
    jField(j, "plan") match
      case JObj(fields) =>
        for (k, v) <- fields do
          parseDate(k).foreach { d =>
            s.plan(d) = mutable.ArrayBuffer.from(jArr(v).map(jStr))
          }
      case _ => ()
    s.scheduled.clear()
    jField(j, "scheduled") match
      case JObj(fields) =>
        for (k, v) <- fields do
          parseDate(k).foreach { d =>
            val buf = mutable.ArrayBuffer[TaskBlock]()
            for blk <- jArr(v) do
              buf += TaskBlock(
                taskId = jStr(jField(blk, "taskId")),
                taskName = jStr(jField(blk, "taskName")),
                startMin = jInt(jField(blk, "startMin")),
                endMin = jInt(jField(blk, "endMin")))
            s.scheduled(d) = buf
          }
      case _ => ()
    s.unplaced.clear()
    for u <- jArr(jField(j, "unplaced")) do s.unplaced += jStr(u)
    s.unplacedInfo.clear()
    for u <- jArr(jField(j, "unplacedInfo")) do
      s.unplacedInfo += UnplacedInfo(
        taskId = jStr(jField(u, "taskId")),
        taskName = jStr(jField(u, "taskName")),
        remainingHours = jInt(jField(u, "remainingHours")),
        deadline = jDate(jField(u, "deadline")),
        availableHours = jInt(jField(u, "availableHours")),
        deficitHours = jInt(jField(u, "deficitHours")),
        reason = jStr(jField(u, "reason")))
    s.dailyReserveHours = jInt(jField(j, "dailyReserveHours"))
    s.reserveBeforeDeadlineDays = jInt(jField(j, "reserveBeforeDeadlineDays"))
    s.planMode = jStr(jField(j, "planMode"))
    s.nextTaskNumber = jOptField(j, "nextTaskNumber").map(jInt).getOrElse(1)

