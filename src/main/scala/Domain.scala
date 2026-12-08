import java.time.LocalDate
import scala.collection.mutable

object Domain:

  def refreshStates(s: AppState): Unit =
    val today = LocalDate.now()
    s.tasks.foreach { t =>
      if t.state == TaskState.Cancelled then ()
      else if t.done >= t.hours then t.state = TaskState.Completed
      else if t.deadline.exists(_.isBefore(today)) then t.state = TaskState.Overdue
      else if t.done > 0 then t.state = TaskState.InProgress
      else t.state = TaskState.Planned
    }

  def routineApplies(r: Routine, day: LocalDate): Boolean =
    if !r.enabled then false
    else
      val dow = day.getDayOfWeek.toString
      val dayMatches = r.daysOfWeek.contains(dow)
      val inValid = r.validFrom.forall(!day.isBefore(_)) &&
        r.validTo.forall(!day.isAfter(_))
      dayMatches && inValid

  def routineHoursFor(r: Routine): Int =
    if r.startTime.nonEmpty && r.endTime.nonEmpty then hoursBetween(r.startTime, r.endTime)
    else r.hours

  def busyHoursFor(b: BusyInterval): Int = hoursBetween(b.startTime, b.endTime)

  def mergeIntervals(intervals: Seq[Interval]): Seq[Interval] =
    if intervals.isEmpty then Seq.empty
    else
      val sorted = intervals.sortBy(i => (i.startMin, i.endMin))
      val result = mutable.ArrayBuffer[Interval]()
      var cur = sorted.head
      for i <- 1 until sorted.length do
        val next = sorted(i)
        if next.startMin <= cur.endMin then
          cur = Interval(cur.startMin, math.max(cur.endMin, next.endMin))
        else
          result += cur
          cur = next
      result += cur
      result.toSeq

  def complementIntervals(merged: Seq[Interval], dayStart: Int, dayEnd: Int): Seq[Interval] =
    val result = mutable.ArrayBuffer[Interval]()
    var cur = dayStart
    for iv <- merged do
      val s = math.max(iv.startMin, dayStart)
      val e = math.min(iv.endMin, dayEnd)
      if s > cur then result += Interval(cur, s)
      if e > cur then cur = e
    if cur < dayEnd then result += Interval(cur, dayEnd)
    result.toSeq

  def routineIntervalsFor(r: Routine): Seq[Interval] =
    if r.startTime.nonEmpty && r.endTime.nonEmpty then
      val start = timeToMinutes(r.startTime)
      val end = timeToMinutes(r.endTime)
      if start == end then Seq.empty
      else if end > start then Seq(Interval(start, end))
      else Seq(Interval(start, 24 * 60), Interval(0, end))
    else
      val from = if r.windowFrom.nonEmpty then timeToMinutes(r.windowFrom) else 0
      val h = routineHoursFor(r)
      if h <= 0 then Seq.empty
      else Seq(Interval(from, math.min(from + h * 60, 24 * 60)))

  def configDayWindow(s: AppState): (Int, Int) =
    val dS = timeToMinutes(s.config.planning.dayStart)
    val dE = timeToMinutes(s.config.planning.dayEnd)
    if dE > dS then (dS, dE) else (0, 24 * 60)

  def computeDailyBudget(s: AppState, day: LocalDate): DailyBudget =
    val routineItems = mutable.ArrayBuffer[(String, Int)]()
    val busyItems = mutable.ArrayBuffer[(String, Int)]()
    val allIntervals = mutable.ArrayBuffer[Interval]()
    val applicable = s.routines.filter(r => routineApplies(r, day))
    for r <- applicable do
      val hrs = routineHoursFor(r)
      if hrs > 0 then
        routineItems += ((r.name, hrs))
        allIntervals ++= routineIntervalsFor(r)
    for b <- s.busy if b.date == day do
      val hrs = busyHoursFor(b)
      busyItems += ((b.name, hrs))
      val start = timeToMinutes(b.startTime)
      val end = timeToMinutes(b.endTime)
      if end > start then allIntervals += Interval(start, end)
      else if end < start then
        allIntervals += Interval(start, 24 * 60)
        allIntervals += Interval(0, end)
    val (dayStartMin, dayEndMin) = configDayWindow(s)
    val merged = mergeIntervals(allIntervals.toSeq)
    val totalCommitted = merged.map(_.lengthMin).sum / 60
    val error =
      if totalCommitted > 24 then Some(s"обязательные занятия занимают $totalCommitted ч (больше 24 ч)")
      else None
    val reserve = s.dailyReserveHours
    val windowHours = (dayEndMin - dayStartMin) / 60
    var freeForTasks = windowHours - totalCommitted - reserve
    if freeForTasks < 0 then freeForTasks = 0
    val freeIntervals =
      if error.isDefined then Seq.empty
      else complementIntervals(merged, dayStartMin, dayEndMin)
    DailyBudget(day, routineItems.toSeq, busyItems.toSeq, totalCommitted,
      reserve, freeForTasks, freeIntervals, error)

  def plannedHoursOnDay(s: AppState, day: LocalDate): Int =
    s.scheduled.get(day).map(_.map(_.hours).sum).getOrElse(0)

  def buildDayDisplay(s: AppState, day: LocalDate): Seq[(Int, Int, String)] =
    val display = mutable.ArrayBuffer[(Int, Int, String)]()
    val applicable = s.routines.filter(r => routineApplies(r, day))
    for r <- applicable do
      if r.startTime.nonEmpty && r.endTime.nonEmpty then
        val start = timeToMinutes(r.startTime)
        var end = timeToMinutes(r.endTime)
        if end < start then end += 24 * 60
        display += ((start, end, r.name))
    for b <- s.busy if b.date == day do
      val start = timeToMinutes(b.startTime)
      var end = timeToMinutes(b.endTime)
      if end < start then end += 24 * 60
      display += ((start, end, b.name))
    for blk <- s.scheduled.getOrElse(day, mutable.ArrayBuffer[TaskBlock]()) do
      display += ((blk.startMin, blk.endMin, blk.taskName))
    val (dayStartMin, dayEndMin) = configDayWindow(s)
    val occupied = mutable.ArrayBuffer[Interval]()
    for r <- applicable do occupied ++= routineIntervalsFor(r)
    for b <- s.busy if b.date == day do
      val start = timeToMinutes(b.startTime)
      val end = timeToMinutes(b.endTime)
      if end > start then occupied += Interval(start, end)
      else if end < start then
        occupied += Interval(start, 24 * 60)
        occupied += Interval(0, end)
    for blk <- s.scheduled.getOrElse(day, mutable.ArrayBuffer[TaskBlock]()) do
      occupied += Interval(blk.startMin, blk.endMin)
    val merged = mergeIntervals(occupied.toSeq)
    val free = complementIntervals(merged, dayStartMin, dayEndMin)
    var reserveMin = s.dailyReserveHours * 60
    for iv <- free do
      if reserveMin > 0 then
        val take = math.min(iv.lengthMin, reserveMin)
        if take > 0 then
          display += ((iv.startMin, iv.startMin + take, "Отдых и резерв"))
          reserveMin -= take
          if iv.endMin > iv.startMin + take then
            display += ((iv.startMin + take, iv.endMin, "Свободное время"))
        else
          display += ((iv.startMin, iv.endMin, "Свободное время"))
      else
        display += ((iv.startMin, iv.endMin, "Свободное время"))
    display.sortBy(_._1).toSeq

  // ---- Дела ----
  def addTask(s: AppState, cmd: Command.AddTask): Either[AppError, Unit] =
    if cmd.hours <= 0 then Left(AppError.InvalidHours(cmd.hours))
    else if !knownPriority(cmd.priority) then Left(AppError.UnknownPriority(cmd.priority))
    else if s.tasks.exists(_.id == cmd.id) then Left(AppError.TaskAlreadyExists(cmd.id))
    else (cmd.startDate, cmd.deadline) match
      case (Some(st), Some(dl)) if dl.isBefore(st) =>
        Left(AppError.InvalidDateRange(st, dl))
      case _ =>
        s.tasks += Task(cmd.id, cmd.name, cmd.description, cmd.hours, 0,
          cmd.startDate, cmd.deadline, cmd.priority, cmd.divisible, cmd.minBlock,
          TaskState.Planned, s.nextTaskNumber)
        s.nextTaskNumber += 1
        Right(())

  def editTask(s: AppState, id: String, u: TaskUpdates): Either[AppError, Unit] =
    s.tasks.find(_.id == id) match
      case None => Left(AppError.TaskNotFound(id))
      case Some(t) =>
        val newHours = u.hours.getOrElse(t.hours)
        if newHours <= 0 then Left(AppError.InvalidHours(newHours))
        else
          val newPriority = u.priority.getOrElse(t.priority)
          if newPriority.nonEmpty && !knownPriority(newPriority) then
            Left(AppError.UnknownPriority(newPriority))
          else
            val newStart = u.startDate.orElse(t.startDate)
            val newDl = u.deadline.orElse(t.deadline)
            (newStart, newDl) match
              case (Some(st), Some(dl)) if dl.isBefore(st) =>
                Left(AppError.InvalidDateRange(st, dl))
              case _ =>
                val idx = s.tasks.indexOf(t)
                s.tasks(idx) = t.copy(
                  name = u.name.getOrElse(t.name),
                  description = u.description.orElse(t.description),
                  hours = newHours,
                  startDate = newStart,
                  deadline = newDl,
                  priority = if newPriority.isEmpty then t.priority else newPriority,
                  divisible = u.divisible.getOrElse(t.divisible),
                  minBlock = u.minBlock.getOrElse(t.minBlock))
                Right(())

  def deleteTask(s: AppState, id: String): Either[AppError, Unit] =
    val before = s.tasks.size
    s.tasks.filterInPlace(_.id != id)
    if s.tasks.size == before then Left(AppError.TaskNotFound(id))
    else
      for (d, blocks) <- s.scheduled do blocks.filterInPlace(_.taskId != id)
      for (d, items) <- s.plan do
        val taskName = id // упрощённо — имя уже недоступно
        s.plan(d) = items.filterNot(_.startsWith(s"$taskName:"))
      Right(())

  def cancelTask(s: AppState, id: String): Either[AppError, Unit] =
    s.tasks.find(_.id == id) match
      case None => Left(AppError.TaskNotFound(id))
      case Some(t) =>
        t.state = TaskState.Cancelled
        Right(())

  def markProgress(s: AppState, id: String, delta: Int): Either[AppError, Unit] =
    s.tasks.find(_.id == id) match
      case None => Left(AppError.TaskNotFound(id))
      case Some(t) =>
        t.done = math.max(0, math.min(t.hours, t.done + delta))
        if t.done >= t.hours then t.state = TaskState.Completed
        else if t.done > 0 then t.state = TaskState.InProgress
        else t.state = TaskState.Planned
        Right(())

  // ---- Регулярные занятия ----
  def addRoutine(s: AppState, cmd: Command.AddRoutine): Either[AppError, Unit] =
    s.routines += Routine(cmd.name, cmd.days, cmd.startTime, cmd.endTime, cmd.hours,
      cmd.validFrom, cmd.validTo, cmd.mandatory, true, cmd.windowFrom, cmd.windowTo, cmd.minBlock)
    Right(())

  def toggleRoutine(s: AppState, name: String): Either[AppError, Unit] =
    s.routines.find(_.name == name) match
      case None => Left(AppError.RoutineNotFound(name))
      case Some(r) =>
        r.enabled = !r.enabled
        Right(())

  // ---- Занятые интервалы ----
  def addBusy(s: AppState, cmd: Command.AddBusy): Either[AppError, Unit] =
    if cmd.startTime.nonEmpty && cmd.endTime.nonEmpty && cmd.startTime == cmd.endTime then
      Left(AppError.InvalidCommand("Время начала и окончания совпадают"))
    else
      s.busy += BusyInterval(cmd.name, cmd.date, cmd.startTime, cmd.endTime, cmd.description)
      Right(())

  // ---- Период / резервы / режим ----
  def setPeriod(s: AppState, start: LocalDate, end: LocalDate): Unit =
    s.periodStart = Some(start)
    s.periodEnd = Some(end)

  def setDailyReserve(s: AppState, h: Int): Either[AppError, Unit] =
    if h < 0 then Left(AppError.NegativeReserve(h))
    else { s.dailyReserveHours = h; Right(()) }

  def setReserveBeforeDeadline(s: AppState, d: Int): Either[AppError, Unit] =
    if d < 0 then Left(AppError.NegativeDeadlineReserve(d))
    else { s.reserveBeforeDeadlineDays = d; Right(()) }

  def chooseMode(s: AppState, m: String): Unit =
    s.planMode = m match
      case "balanced" | "сбалансированное" => PlanMode.Even
      case "early" | "раннее" => PlanMode.Early
      case "even" | "равномерное" => PlanMode.Even
      case _ => PlanMode.Early

  def markUnavailable(s: AppState, day: LocalDate): Unit =
    s.unavailableDays += day
    s.plan.remove(day)
    s.scheduled.remove(day)

  // ---- Планирование ----
  def effectiveStart(t: Task): LocalDate =
    t.startDate.getOrElse(LocalDate.of(0, 1, 1))

  def effectiveDeadline(s: AppState, t: Task): LocalDate =
    t.deadline match
      case None => LocalDate.of(9999, 12, 31)
      case Some(dl) if s.reserveBeforeDeadlineDays > 0 =>
        dl.minusDays(s.reserveBeforeDeadlineDays)
      case Some(dl) => dl

  def buildPlan(s: AppState): Either[AppError, Unit] =
    (s.periodStart, s.periodEnd) match
      case (Some(start), Some(end)) => buildPlanFrom(s, start)
      case _ => Left(AppError.PeriodNotSet)

  def buildPlanFrom(s: AppState, fromDay: LocalDate): Either[AppError, Unit] =
    (s.periodStart, s.periodEnd) match
      case (Some(pStart), Some(pEnd)) =>
        val errs = Validation.validateState(s)
        if errs.nonEmpty then Left(AppError.StateValidationErrors(errs.toList))
        else
          val days = datesInRange(fromDay, pEnd)
          if days.isEmpty then Left(AppError.NoDaysToPlan)
          else
            for d <- days do
              s.plan.remove(d)
              s.scheduled.remove(d)
            s.unplaced.clear()
            s.unplacedInfo.clear()

            val maxTaskHours = s.config.planning.maximumTaskHoursPerDay
            val freeHoursMap = mutable.Map[LocalDate, Int]()
            for d <- days do
              s.plan(d) = mutable.ArrayBuffer[String]()
              s.scheduled(d) = mutable.ArrayBuffer[TaskBlock]()
              if s.unavailableDays.contains(d) then freeHoursMap(d) = 0
              else
                val b = computeDailyBudget(s, d)
                if b.error.isDefined then freeHoursMap(d) = 0
                else freeHoursMap(d) = math.min(b.freeForTasksHours, maxTaskHours)

            val remaining = mutable.Map[String, Int]()
            for t <- s.tasks do
              if t.state == TaskState.Cancelled then remaining(t.id) = 0
              else remaining(t.id) = math.max(0, t.hours - t.done)

            val activeTasks = s.tasks.filter(t => t.state != TaskState.Cancelled && remaining(t.id) > 0)

            val sorted = activeTasks.sortBy { t =>
              (effectiveDeadline(s, t), priorityRank(t.priority), t.createdAt)
            }

            val dayFree = mutable.Map[LocalDate, Int]()
            for d <- days do dayFree(d) = freeHoursMap.getOrElse(d, 0)

            val freeIntervalsMap = mutable.Map[LocalDate, mutable.ArrayBuffer[Interval]]()
            for d <- days do
              if s.unavailableDays.contains(d) then freeIntervalsMap(d) = mutable.ArrayBuffer[Interval]()
              else
                val b = computeDailyBudget(s, d)
                if b.error.isDefined then freeIntervalsMap(d) = mutable.ArrayBuffer[Interval]()
                else freeIntervalsMap(d) = mutable.ArrayBuffer.from(b.freeIntervals)

            val minBlockConfig = s.config.planning.minimumTaskBlockMinutes
            val maxBlockConfig = s.config.planning.maximumTaskBlockMinutes

            def allocateInDay(day: LocalDate, t: Task, wantHours: Int): Int =
              var remainingMin = wantHours * 60
              var allocatedMin = 0
              val intervals = freeIntervalsMap(day)
              var i = 0
              while i < intervals.length && remainingMin > 0 do
                val iv = intervals(i)
                var canMin = math.min(iv.lengthMin, remainingMin)
                canMin = math.min(canMin, maxBlockConfig)
                canMin = (canMin / 60) * 60
                val minBlockMin = math.max(t.minBlock * 60, minBlockConfig)
                if canMin > 0 then
                  if !t.divisible && canMin < remainingMin then canMin = 0
                  else if t.divisible && canMin < minBlockMin && canMin < remainingMin then canMin = 0
                if canMin > 0 then
                  val start = iv.startMin
                  val end = start + canMin
                  s.scheduled(day) += TaskBlock(t.id, t.name, start, end)
                  s.plan(day) += s"${t.name}: ${canMin / 60}ч (${minutesToTime(start)}–${minutesToTime(end)})"
                  allocatedMin += canMin
                  remainingMin -= canMin
                  if canMin >= iv.lengthMin then intervals.remove(i)
                  else { intervals(i) = Interval(iv.startMin + canMin, iv.endMin); i += 1 }
                else i += 1
              allocatedMin / 60

            val isEven = s.planMode == PlanMode.Even
            for t <- sorted do
              val effD = effectiveDeadline(s, t)
              val effS = effectiveStart(t)
              for d <- days do
                if remaining(t.id) > 0 && !d.isBefore(effS) && !d.isAfter(effD) && dayFree(d) > 0 then
                  if t.divisible then
                    var want = remaining(t.id)
                    if isEven then
                      var remDays = 0
                      for dd <- days do
                        if !dd.isBefore(d) && !dd.isAfter(effD) then remDays += 1
                      if remDays > 0 then
                        val per = math.ceil(remaining(t.id).toDouble / remDays).toInt
                        if per < want then want = per
                    var canTake = math.min(dayFree(d), want)
                    if canTake < t.minBlock && canTake < remaining(t.id) then canTake = 0
                    if canTake > 0 then
                      val actually = allocateInDay(d, t, canTake)
                      if actually > 0 then
                        remaining(t.id) -= actually
                        dayFree(d) -= actually
                  else
                    if dayFree(d) >= remaining(t.id) then
                      val actually = allocateInDay(d, t, remaining(t.id))
                      if actually == remaining(t.id) then
                        dayFree(d) -= actually
                        remaining(t.id) = 0

            for t <- s.tasks do
              if t.state != TaskState.Cancelled && remaining(t.id) > 0 then
                s.unplaced += s"${t.name} (${remaining(t.id)}ч)"
                val effD = effectiveDeadline(s, t)
                val avail = days.filter(d => !d.isBefore(effectiveStart(t)) && !d.isAfter(effD))
                  .map(d => dayFree.getOrElse(d, 0)).sum
                val deficit = math.max(0, remaining(t.id) - avail)
                val reason =
                  if s.unavailableDays.nonEmpty then "есть недоступные дни"
                  else if s.busy.exists(b => !b.date.isBefore(fromDay) && !b.date.isAfter(effD)) then "занятые интервалы"
                  else "недостаточно свободного времени"
                s.unplacedInfo += UnplacedInfo(t.id, t.name, remaining(t.id), t.deadline, avail, deficit, reason)
                t.state = TaskState.Unplaced

            refreshStates(s)
            Right(())
      case _ => Left(AppError.PeriodNotSet)

