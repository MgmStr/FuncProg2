import Configs.AppConfig
import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all.*

import java.io.{File, FileWriter, PrintWriter}
import java.time.LocalDate
import scala.collection.mutable
import scala.util.{Failure, Success, Try}

def escapeJson(s: String): String =
  val sb = new StringBuilder
  var i = 0
  while i < s.length do
    val c = s.charAt(i)
    c match
      case '"'  => sb.append("\\\"")
      case '\\' => sb.append("\\\\")
      case '\n' => sb.append("\\n")
      case '\r' => sb.append("\\r")
      case '\t' => sb.append("\\t")
      case c if c < ' ' => sb.append(f"\\u${c.toInt}%04x")
      case c => sb.append(c)
    i += 1
  sb.toString

def jsonToString(j: Json, indent: Int = 0): String = j match
  case JStr(s) => "\"" + escapeJson(s) + "\""
  case JNum(n) => if n == n.toLong.toDouble then n.toLong.toString else n.toString
  case JBool(b) => b.toString
  case JNull => "null"
  case JArr(items) =>
    if items.isEmpty then "[]"
    else
      val pad = "  " * (indent + 1)
      val closePad = "  " * indent
      items.map(i => pad + jsonToString(i, indent + 1)).mkString("[\n", ",\n", "\n" + closePad + "]")
  case JObj(fields) =>
    if fields.isEmpty then "{}"
    else
      val pad = "  " * (indent + 1)
      val closePad = "  " * indent
      fields.toSeq.map { case (k, v) =>
        pad + "\"" + escapeJson(k) + "\": " + jsonToString(v, indent + 1)
      }.mkString("{\n", ",\n", "\n" + closePad + "}")

def jStr(j: Json): String = j match
  case JStr(s) => s
  case JNull => ""
  case _ => throw new RuntimeException("Ожидалась строка")

def jStrOpt(j: Json): Option[String] = j match
  case JStr(s) if s.nonEmpty => Some(s)
  case _ => None

def jInt(j: Json): Int = j match
  case JNum(n) => n.toInt
  case JStr(s) => s.toInt
  case _ => throw new RuntimeException("Ожидалось число")

def jBool(j: Json): Boolean = j match
  case JBool(b) => b
  case JStr(s)  => s == "true"
  case _ => throw new RuntimeException("Ожидалось логическое значение")

def jArr(j: Json): List[Json] = j match
  case JArr(items) => items
  case _ => throw new RuntimeException("Ожидался массив")

def jField(j: Json, name: String): Json = j match
  case JObj(fields) => fields.getOrElse(name, JNull)
  case _ => throw new RuntimeException("Ожидался объект")

def jOptField(j: Json, name: String): Option[Json] = j match
  case JObj(fields) => fields.get(name)
  case _ => None

def jDate(j: Json): Option[LocalDate] = jStrOpt(j).flatMap(parseDate)

object PlanMode:
  val Early = "раннее"
  val Even = "равномерное"
  val Balanced = "сбалансированное"

case class Task(
     id: String,
     name: String,
     description: Option[String],
     hours: Int,
     var done: Int,
     startDate: Option[LocalDate],
     deadline: Option[LocalDate],
     priority: String,
     divisible: Boolean,
     minBlock: Int,
     var state: String,
     createdAt: Int = 0):
  def remaining: Int = hours - done

case class Routine(
     name: String,
     daysOfWeek: Seq[String],
     startTime: String,
     endTime: String,
     hours: Int,
     validFrom: Option[LocalDate],
     validTo: Option[LocalDate],
     mandatory: Boolean,
     var enabled: Boolean,
     windowFrom: String,
     windowTo: String,
     minBlock: Int)

case class BusyInterval(
     name: String,
     date: LocalDate,
     startTime: String,
     endTime: String,
     description: Option[String])

case class TaskBlock(
     taskId: String,
     taskName: String,
     startMin: Int,
     endMin: Int):
  def lengthMin: Int = endMin - startMin
  def hours: Int = lengthMin / 60

case class UnplacedInfo(
     taskId: String,
     taskName: String,
     remainingHours: Int,
     deadline: Option[LocalDate],
     availableHours: Int,
     deficitHours: Int,
     reason: String)

case class Interval(startMin: Int, endMin: Int):
  def lengthMin: Int = endMin - startMin

case class DailyBudget(
     day: LocalDate,
     routineItems: Seq[(String, Int)],
     busyItems: Seq[(String, Int)],
     totalCommittedHours: Int,
     reserveHours: Int,
     freeForTasksHours: Int,
     freeIntervals: Seq[Interval],
     error: Option[String])


def parseDate(s: String): Option[LocalDate] =
  if s == null || s.trim.isEmpty then None
  else Try(LocalDate.parse(s.trim)).toOption

def timeToMinutes(t: String): Int =
  val parts = t.split(":")
  if parts.length != 2 then 0
  else parts(0).trim.toIntOption.getOrElse(0) * 60 + parts(1).trim.toIntOption.getOrElse(0)

def minutesToTime(m: Int): String =
  val mm = ((m % (24 * 60)) + 24 * 60) % (24 * 60)
  val h = mm / 60
  val mn = mm % 60
  f"$h%02d:$mn%02d"

def hoursBetween(start: String, end: String): Int =
  if start.isEmpty || end.isEmpty then 0
  else
    var diff = timeToMinutes(end) - timeToMinutes(start)
    if diff < 0 then diff = diff + 24 * 60
    diff / 60

def datesInRange(start: LocalDate, end: LocalDate): Seq[LocalDate] =
  val buf = mutable.ArrayBuffer[LocalDate]()
  var cur = start
  while !cur.isAfter(end) do
    buf += cur
    cur = cur.plusDays(1)
  buf.toSeq

def priorityRank(p: String): Int = p match
  case "высокий" | "high" | "критический" | "critical" => 0
  case "средний" | "normal" => 1
  case "низкий" | "low" => 2
  case _ => 3

def knownPriority(p: String): Boolean =
  Seq("высокий","средний","низкий","критический","low","normal","high","critical").contains(p)

def weekdayRu(d: LocalDate): String = d.getDayOfWeek.toString match
  case "MONDAY" => "Понедельник"
  case "TUESDAY" => "Вторник"
  case "WEDNESDAY" => "Среда"
  case "THURSDAY" => "Четверг"
  case "FRIDAY" => "Пятница"
  case "SATURDAY" => "Суббота"
  case "SUNDAY" => "Воскресенье"
  case other => other

def monthRu(m: Int): String = m match
  case 1 => "января"; case 2 => "февраля"; case 3 => "марта"
  case 4 => "апреля"; case 5 => "мая";    case 6 => "июня"
  case 7 => "июля";   case 8 => "августа"; case 9 => "сентября"
  case 10 => "октября"; case 11 => "ноября"; case 12 => "декабря"
  case _ => ""

def formatDateRu(d: LocalDate): String =
  s"${d.getDayOfMonth} ${monthRu(d.getMonthValue)} ${d.getYear}"

def formatInterval(start: Int, end: Int): String =
  s"${minutesToTime(start)}–${minutesToTime(end)}"


def initDefaultRoutines(s: AppState): IO[Unit] = IO.delay {
  val allDays = Seq("MONDAY","TUESDAY","WEDNESDAY","THURSDAY","FRIDAY","SATURDAY","SUNDAY")
  if s.config.defaultRoutines.nonEmpty then
    for rc <- s.config.defaultRoutines do
      val days = rc.days.map(_.toUpperCase)
      val hrs = if rc.durationMinutes > 0 then rc.durationMinutes / 60
      else hoursBetween(rc.start, rc.end)
      s.routines += Routine(
        name = rc.name,
        daysOfWeek = if days.nonEmpty then days else allDays,
        startTime = rc.start, endTime = rc.end, hours = hrs,
        validFrom = None, validTo = None,
        mandatory = true, enabled = true,
        windowFrom = rc.allowedFrom, windowTo = rc.allowedTo,
        minBlock = if rc.minimumBlockMinutes > 0 then rc.minimumBlockMinutes / 60 else 0)
  else
    s.routines += Routine("Сон", allDays, "23:30", "07:30", 8,
      None, None, true, true, "", "", 0)
    s.routines += Routine("Питание", allDays, "", "", 3,
      None, None, true, true, "07:00", "22:00", 1)
}

def applyConfig(s: AppState, cfg: AppConfig): IO[Unit] = IO.delay {
  s.config = cfg
  s.dailyReserveHours = cfg.planning.dailyReserveMinutes / 60
  s.reserveBeforeDeadlineDays = cfg.planning.deadlineReserveDays
  s.planMode = cfg.defaultPlanningMode match
    case "balanced" | "сбалансированное" => PlanMode.Even
    case "early" | "раннее"              => PlanMode.Early
    case "even" | "равномерное"          => PlanMode.Even
    case _                               => PlanMode.Early
}

def resetState(s: AppState): IO[Unit] =
  IO.delay {
    s.tasks.clear(); s.routines.clear(); s.busy.clear()
    s.unavailableDays.clear(); s.plan.clear(); s.scheduled.clear()
    s.unplaced.clear(); s.unplacedInfo.clear()
    s.periodStart = None; s.periodEnd = None
    s.dailyReserveHours = s.config.planning.dailyReserveMinutes / 60
    s.reserveBeforeDeadlineDays = s.config.planning.deadlineReserveDays
    s.planMode = PlanMode.Early
    s.nextTaskNumber = 1
  } >> initDefaultRoutines(s)

def saveReport(s: AppState, name: String): IO[Either[AppError, String]] =
  IO.blocking {
    Try {
      val dir = new File(s.config.reportDirectory)
      if !dir.exists() then dir.mkdirs()
      val file = new File(dir, name)
      val w = new PrintWriter(file, "UTF-8")
      try w.println(buildReport(s))
      finally w.close()
      file.getPath
    } match
      case Success(p) => Right(p)
      case Failure(e) => Left(AppError.IoError(e.getMessage, Some(e)))
  }

@main def MenuDemo2(): Unit =
  val state = new AppState

  ConfigLoader.load("config.json") match
    case Right(cfg) =>
      val cfgErrs = Validation.validateConfig(cfg)
      if cfgErrs.nonEmpty then
        println("Конфигурация некорректна, применяется базовый шаблон:")
        cfgErrs.foreach(e => println(s"  - $e"))
        applyConfig(state, AppConfig.default)
      else
        applyConfig(state, cfg)
    case Left(err) =>
      println(s"Не удалось загрузить конфигурацию: $err")
      println("Используется базовый шаблон.")
      applyConfig(state, AppConfig.default)

  StateStore.load(state, state.config.stateFile) match
    case Right(_) =>
      if state.routines.isEmpty then initDefaultRoutines(state)
    case Left(err) =>
      println(s"Файл состояния повреждён: $err")
      println("Запуск с чистым состоянием.")
      resetState(state)
      if state.routines.isEmpty then initDefaultRoutines(state)

  Domain.refreshStates(state)

  var running = true
  while running do
    val cmd = UI.readCommand
    Executor.execute(state, cmd) match
      case Left(AppError.ExitRequested) =>
        running = false
        StateStore.save(state, state.config.stateFile) match
          case Right(_) => ()
          case Left(e) => println(s"Не удалось сохранить состояние при выходе: $e")
        UI.renderSuccess(cmd, state)
      case Left(err) => UI.renderError(err)
      case Right(ns) =>
        Domain.refreshStates(ns)
        UI.renderSuccess(cmd, ns)