import java.time.LocalDate
import scala.annotation.tailrec
import scala.io.StdIn

object UI:
  def prompt(msg: String): String =
    print(msg)
    val line = StdIn.readLine()
    if line == null then "" else line.trim

  def promptOpt(msg: String): Option[String] =
    val s = prompt(msg)
    if s.isEmpty then None else Some(s)

  def promptInt(msg: String): Int =
    @tailrec
    def loop(): Int =
      prompt(msg).toIntOption match
        case Some(n) => n
        case None =>
          println("Введите целое число")
          loop()
    loop()

  def promptYesNo(msg: String): Boolean =
    val s = prompt(msg).toLowerCase
    s == "да" || s == "д" || s == "yes" || s == "y"

  def promptDate(msg: String): Option[LocalDate] =
    val s = prompt(msg)
    if s.isEmpty then None
    else parseDate(s) match
      case some @ Some(_) => some
      case None =>
        println("Некорректная дата, используйте ГГГГ-ММ-ДД")
        promptDate(msg)

  def promptDateRequired(msg: String): LocalDate =
    promptDate(msg).getOrElse {
      println("Дата обязательна")
      promptDateRequired(msg)
    }

  def readCommand: Command =
    println()
    println("1. Дела")
    println("2. Регулярные занятия")
    println("3. Разовые занятые интервалы")
    println("4. Планирование")
    println("5. Резервы и режим")
    println("6. Просмотр плана")
    println("7. Отметить прогресс")
    println("8. Отметить недоступный день")
    println("9. Перегрузка / невмещённые")
    println("10. Сохранить отчёт")
    println("11. Сохранить состояние")
    println("12. Перезагрузить конфигурацию")
    println("13. Сбросить состояние")
    println("0. Выход")
    prompt("Выбор: ") match
      case "1" => readTasksMenu()
      case "2" => readRoutinesMenu()
      case "3" => readBusyMenu()
      case "4" => readPlanMenu()
      case "5" => readReservesMenu()
      case "6" => readViewMenu()
      case "7" => Command.MarkProgress(prompt("Идентификатор дела: "), promptInt("Сколько часов выполнено: "))
      case "8" => Command.MarkUnavailable(promptDateRequired("Недоступная дата: "))
      case "9" => Command.ShowOverload
      case "10" => Command.SaveReport(prompt("Имя файла отчёта: "))
      case "11" => Command.SaveState
      case "12" => Command.ReloadConfig
      case "13" => Command.ResetState
      case "0" => Command.Exit
      case _ => println("Не понял выбор"); readCommand

  def readTasksMenu(): Command =
    println("1.1. Показать дела")
    println("1.2. Добавить дело")
    println("1.3. Изменить дело")
    println("1.4. Удалить дело")
    println("1.5. Отменить дело")
    println("1.0. Назад")
    prompt("Выбор: ") match
      case "1.1" => Command.ShowTasks
      case "1.2" => readAddTask()
      case "1.3" => readEditTask()
      case "1.4" => Command.DeleteTask(prompt("Идентификатор дела: "))
      case "1.5" => Command.CancelTask(prompt("Идентификатор дела: "))
      case _ => readCommand

  def readRoutinesMenu(): Command =
    println("2.1. Показать")
    println("2.2. Добавить")
    println("2.3. Включить/отключить")
    println("2.0. Назад")
    prompt("Выбор: ") match
      case "2.1" => Command.ShowRoutines
      case "2.2" => readAddRoutine()
      case "2.3" => Command.ToggleRoutine(prompt("Название занятия: "))
      case _ => readCommand

  def readBusyMenu(): Command =
    println("3.1. Показать")
    println("3.2. Добавить")
    println("3.0. Назад")
    prompt("Выбор: ") match
      case "3.1" => Command.ShowBusy
      case "3.2" => readAddBusy()
      case _ => readCommand

  def readPlanMenu(): Command =
    println("4.1. Выбрать период")
    println("4.2. Построить план")
    println("4.3. Перестроить план")
    println("4.4. Показать расчёт дня")
    println("4.0. Назад")
    prompt("Выбор: ") match
      case "4.1" =>
        val s = promptDateRequired("Начало периода: ")
        val e = promptDateRequired("Конец периода: ")
        Command.SetPeriod(s, e)
      case "4.2" => Command.BuildPlan
      case "4.3" => Command.RebuildPlan
      case "4.4" => Command.ShowDailyBudget(promptDateRequired("Дата: "))
      case _ => readCommand

  def readReservesMenu(): Command =
    println("5.1. Показать")
    println("5.2. Ежедневный резерв")
    println("5.3. Резерв перед сроком (дней)")
    println("5.4. Режим планирования")
    println("5.0. Назад")
    prompt("Выбор: ") match
      case "5.1" => Command.ShowReserves
      case "5.2" => Command.SetDailyReserve(promptInt("Ежедневный резерв (часов): "))
      case "5.3" => Command.SetReserveBeforeDeadline(promptInt("Резерв перед сроком (дней): "))
      case "5.4" =>
        println("1. раннее  2. равномерное")
        prompt("Выбор: ") match
          case "1" => Command.ChooseMode(PlanMode.Early)
          case "2" => Command.ChooseMode(PlanMode.Even)
          case _ => readCommand
      case _ => readCommand

  def readViewMenu(): Command =
    println("6.1. На день")
    println("6.2. На неделю")
    println("6.3. На весь период")
    println("6.4. Расписание выбранного дела")
    println("6.0. Назад")
    prompt("Выбор: ") match
      case "6.1" => Command.ViewDay(promptDateRequired("Дата: "))
      case "6.2" => Command.ViewWeek(promptDateRequired("Начало недели: "))
      case "6.3" => Command.ViewAll
      case "6.4" => Command.ViewTaskSchedule(prompt("Идентификатор дела: "))
      case _ => readCommand

  def readAddTask(): Command.AddTask =
    val id = prompt("Идентификатор дела: ")
    val name = prompt("Название: ")
    val desc = promptOpt("Описание (пусто — пропустить): ")
    val hours = promptInt("Трудоёмкость (часов): ")
    val start = promptDate("Дата начала (пусто — без ограничений): ")
    val dl = promptDate("Срок завершения (пусто — без ограничений): ")
    val pr = prompt("Приоритет (низкий/средний/высокий/критический): ")
    val div = promptYesNo("Можно делить на части? (да/нет): ")
    val minB = if div then promptInt("Минимальная продолжительность блока (часов): ") else hours
    Command.AddTask(id, name, desc, hours, start, dl, pr, div, minB)

  def readEditTask(): Command.EditTask =
    val id = prompt("Идентификатор дела: ")
    val name = promptOpt(s"Новое название (пусто — оставить): ")
    val desc = promptOpt("Новое описание (пусто — оставить): ")
    val hours = promptOpt("Трудоёмкость (пусто — оставить): ").map(_.toInt)
    val start = promptDate("Новая дата начала (пусто — оставить): ")
    val dl = promptDate("Новый срок (пусто — оставить): ")
    val pr = promptOpt("Новый приоритет (пусто — оставить): ")
    val div = Some(promptYesNo("Делить на части? (да/нет): "))
    val minB = if div.contains(true) then Some(promptInt("Мин. блок (часов): ")) else None
    Command.EditTask(id, TaskUpdates(name, desc, hours, start, dl, pr, div, minB))

  def readAddRoutine(): Command.AddRoutine =
    val name = prompt("Название занятия: ")
    val daysStr = prompt("Дни недели через запятую (ПН,ВТ,СР,ЧТ,ПТ,СБ,ВС): ")
    val days = daysStr.split(",").map(_.trim.toUpperCase).filter(_.nonEmpty).toSeq
    val strict = promptYesNo("Задать строгое время начала/окончания? (да/нет): ")
    var startTime = ""; var endTime = ""; var hours = 0
    var windowFrom = ""; var windowTo = ""; var minBlock = 0
    if strict then
      startTime = prompt("Время начала: ")
      endTime = prompt("Время окончания: ")
      hours = hoursBetween(startTime, endTime)
    else
      hours = promptInt("Общая продолжительность (часов): ")
      windowFrom = prompt("Допустимое время с: ")
      windowTo = prompt("Допустимое время до: ")
      minBlock = promptInt("Минимальный отдельный блок (часов): ")
    val vf = promptDate("Период действия с (пусто — без ограничений): ")
    val vt = promptDate("Период действия до (пусто — без ограничений): ")
    val mand = promptYesNo("Обязательное занятие? (да/нет): ")
    Command.AddRoutine(name, days, startTime, endTime, hours, windowFrom, windowTo, minBlock, vf, vt, mand)

  def readAddBusy(): Command.AddBusy =
    val name = prompt("Название события: ")
    val date = promptDateRequired("Дата: ")
    val st = prompt("Время начала: ")
    val en = prompt("Время окончания: ")
    val desc = promptOpt("Описание (пусто — пропустить): ")
    Command.AddBusy(name, date, st, en, desc)

  // ---- Рендеринг ошибок ----
  def renderError(err: AppError): Unit = err match
    case AppError.TaskNotFound(id) => println(s"Дело '$id' не найдено")
    case AppError.TaskAlreadyExists(id) => println(s"Дело '$id' уже существует")
    case AppError.RoutineNotFound(n) => println(s"Занятие '$n' не найдено")
    case AppError.InvalidHours(h) => println(s"Некорректная трудоёмкость: $h")
    case AppError.InvalidDateRange(s, d) => println(s"Срок $d раньше даты начала $s")
    case AppError.UnknownPriority(r) => println(s"Неизвестный приоритет '$r'")
    case AppError.MinBlockTooLarge(m, r) => println(s"Мин.блок $m больше остатка $r")
    case AppError.RoutineOverlap(a, b, d) => println(s"Пересечение '$a' и '$b' в $d")
    case AppError.ConfigValidationErrors(es) => println("Ошибки конфигурации:"); es.foreach(e => println(s"  - $e"))
    case AppError.StateValidationErrors(es) => println("Ошибки в данных:"); es.foreach(e => println(s"  - $e"))
    case AppError.IoError(m, _) => println(s"Ошибка ввода-вывода: $m")
    case AppError.InvalidCommand(m) => println(s"Некорректная команда: $m")
    case AppError.PeriodNotSet => println("Сначала выберите период планирования")
    case AppError.NoDaysToPlan => println("Нет дней для планирования")
    case AppError.NegativeReserve(v) => println(s"Резерв не может быть отрицательным: $v")
    case AppError.NegativeDeadlineReserve(v) => println(s"Резерв перед сроком не может быть отрицательным: $v")
    case AppError.ExitRequested => ()

  // ---- Рендеринг успешных результатов ----
  def renderSuccess(cmd: Command, s: AppState): Unit = cmd match
    case Command.ShowTasks =>
      if s.tasks.isEmpty then println("Список дел пуст")
      else s.tasks.foreach { t =>
        println(
          s"${t.id} | ${t.name} | ${t.hours}ч | выполнено ${t.done}ч | " +
            s"с ${t.startDate.map(_.toString).getOrElse("-")} по ${t.deadline.map(_.toString).getOrElse("-")} | " +
            s"приоритет: ${t.priority} | делится: ${if t.divisible then "да" else "нет"} | " +
            s"мин.блок: ${t.minBlock}ч | состояние: ${t.state}")
        t.description.foreach(d => println(s"  описание: $d"))
      }
    case Command.AddTask(_, n, _, _, _, _, _, _, _) => println(s"Дело '$n' добавлено")
    case Command.EditTask(id, _) => println(s"Дело '$id' изменено")
    case Command.DeleteTask(id) => println(s"Дело '$id' удалено")
    case Command.CancelTask(id) =>
      s.tasks.find(_.id == id).foreach(t => println(s"Дело '${t.name}' отменено"))
    case Command.MarkProgress(id, delta) =>
      s.tasks.find(_.id == id).foreach { t =>
        println(s"Дело: ${t.name}")
        println(s"Добавлено: $delta ч")
        println(s"Всего выполнено: ${t.done} ч")
        println(s"Осталось: ${t.remaining} ч")
      }
    case Command.ShowRoutines =>
      if s.routines.isEmpty then println("Регулярных занятий нет")
      else s.routines.foreach { r =>
        val time =
          if r.startTime.nonEmpty && r.endTime.nonEmpty then s"${r.startTime}-${r.endTime}"
          else s"гибкое, окно ${r.windowFrom}-${r.windowTo}, мин.блок ${r.minBlock}ч"
        val period = (r.validFrom, r.validTo) match
          case (None, None) => "без ограничения"
          case (a, b) => s"${a.map(_.toString).getOrElse("")}..${b.map(_.toString).getOrElse("")}"
        println(
          s"${r.name} | дни: ${r.daysOfWeek.mkString(",")} | $time | " +
            s"${Domain.routineHoursFor(r)}ч | период: $period | " +
            s"обязательное: ${if r.mandatory then "да" else "нет"} | " +
            s"включено: ${if r.enabled then "да" else "нет"}")
      }
    case Command.AddRoutine(n, _, _, _, _, _, _, _, _, _, _) => println(s"Занятие '$n' добавлено")
    case Command.ToggleRoutine(n) =>
      s.routines.find(_.name == n).foreach(r =>
        println(s"Занятие '${r.name}' теперь ${if r.enabled then "включено" else "отключено"}"))
    case Command.ShowBusy =>
      if s.busy.isEmpty then println("Разовых занятых интервалов нет")
      else s.busy.foreach { b =>
        println(s"${b.date} ${b.startTime}-${b.endTime} | ${b.name} | ${Domain.busyHoursFor(b)}ч")
        b.description.foreach(d => println(s"  описание: $d"))
      }
    case Command.AddBusy(_, d, _, _, _) => println(s"Разовый интервал на $d добавлен")
    case Command.SetPeriod(a, b) => println(s"Период: с $a по $b")
    case Command.BuildPlan | Command.RebuildPlan => println("План построен")
    case Command.ShowDailyBudget(day) =>
      val b = Domain.computeDailyBudget(s, day)
      println(s"=== $day ===")
      val (dS, dE) = Domain.configDayWindow(s)
      println(f"${"Планируемая часть дня"}%-40s ${minutesToTime(dS)} - ${minutesToTime(dE)}")
      for (name, hrs) <- b.routineItems do println(f"$name%-40s $hrs ч")
      for (name, hrs) <- b.busyItems do println(f"$name%-40s $hrs ч")
      println(f"${"Итого обязательного"}%-40s ${b.totalCommittedHours} ч")
      println(f"${"Резерв"}%-40s ${b.reserveHours} ч")
      b.error match
        case Some(e) => println(s"ОШИБКА: $e")
        case None =>
          println(f"${"Свободно для дел"}%-40s ${b.freeForTasksHours} ч")
          println("Свободные интервалы:")
          if b.freeIntervals.isEmpty then println("  (нет)")
          else b.freeIntervals.foreach { iv =>
            val total = iv.lengthMin; val h = total / 60; val m = total % 60
            val lenStr = if m == 0 then s"${h}ч" else s"${h}ч ${m}м"
            println(s"  ${minutesToTime(iv.startMin)} - ${minutesToTime(iv.endMin)} ($lenStr)")
          }
    case Command.ViewDay(day) =>
      val b = Domain.computeDailyBudget(s, day)
      println(s"План на $day")
      b.error match
        case Some(e) => println(s"ОШИБКА: $e")
        case None =>
          val items = Domain.buildDayDisplay(s, day)
          if items.isEmpty then println("(пусто)")
          else items.foreach { case (st, en, label) =>
            println(f"${formatInterval(st, en)}%-13s $label")
          }
          val planned = Domain.plannedHoursOnDay(s, day)
          val freeUnplanned = math.max(0, b.freeForTasksHours - planned)
          println(s"\nПлановая загрузка: $planned ч")
          println(s"Обязательные занятия: ${b.totalCommittedHours} ч")
          println(s"Резерв: ${b.reserveHours} ч")
          println(s"Свободное незапланированное время: $freeUnplanned ч")
    case Command.ViewWeek(start) =>
      for i <- 0 until 7 do
        val date = start.plusDays(i)
        val b = Domain.computeDailyBudget(s, date)
        val planned = Domain.plannedHoursOnDay(s, date)
        val avail = b.freeForTasksHours
        val filled =
          if avail <= 0 then 0
          else math.min(10, math.round(planned.toDouble / avail * 10).toInt)
        val bar = "█" * filled + "░" * (10 - filled)
        println(f"${weekdayRu(date)}%-12s $bar  $planned из $avail доступных часов")
        println(f"    обязательные: ${b.totalCommittedHours}ч, резерв: ${b.reserveHours}ч, " +
          s"свободно: ${math.max(0, avail - planned)}ч")
    case Command.ViewAll =>
      if s.plan.isEmpty then println("Плана нет")
      else s.plan.toSeq.sortBy(_._1).foreach { case (d, _) =>
        println(s"--- $d ---")
        val items = Domain.buildDayDisplay(s, d)
        if items.isEmpty then println("(пусто)")
        else items.foreach { case (st, en, label) =>
          println(f"${formatInterval(st, en)}%-13s $label")
        }
      }
    case Command.ViewTaskSchedule(id) =>
      s.tasks.find(_.id == id) match
        case None => println(s"Дело '$id' не найдено")
        case Some(t) =>
          println(s"Дело: ${t.name}")
          println(s"Трудоёмкость: ${t.hours}ч, выполнено: ${t.done}ч, осталось: ${t.remaining}ч")
          println(s"Срок: ${t.deadline.map(_.toString).getOrElse("-")}, приоритет: ${t.priority}, состояние: ${t.state}")
          var any = false
          for (d, blocks) <- s.scheduled.toSeq.sortBy(_._1) do
            for b <- blocks if b.taskId == id do
              any = true
              println(s"$d ${minutesToTime(b.startMin)}–${minutesToTime(b.endMin)} (${b.hours}ч)")
          if !any then println("Дело не размещено в плане")
    case Command.ShowReserves =>
      println(s"Ежедневный резерв: ${s.dailyReserveHours} ч")
      println(s"Резерв перед сроком: ${s.reserveBeforeDeadlineDays} дн.")
      println(s"Режим планирования: ${s.planMode}")
    case Command.SetDailyReserve(h) => println(s"Ежедневный резерв: $h ч")
    case Command.SetReserveBeforeDeadline(d) => println(s"Резерв перед сроком: $d дн.")
    case Command.ChooseMode(m) => println(s"Режим: $m")
    case Command.MarkUnavailable(day) => println(s"$day отмечено как недоступное")
    case Command.ShowOverload =>
      println("Невмещённые дела")
      if s.unplacedInfo.isEmpty then println("(нет)")
      else s.unplacedInfo.foreach(u =>
        println(s"${u.taskName} — осталось ${u.remainingHours}ч, " +
          s"срок ${u.deadline.map(_.toString).getOrElse("-")}, " +
          s"доступно ${u.availableHours}ч, дефицит ${u.deficitHours}ч (${u.reason})"))
    case Command.SaveReport(path) => println(s"Отчёт сохранён в $path")
    case Command.SaveState => println(s"Состояние сохранено в ${s.config.stateFile}")
    case Command.ReloadConfig => println("Конфигурация перезагружена")
    case Command.ResetState => println("Состояние сброшено")
    case Command.Exit => println("Работа завершена")
    case _ => ()
