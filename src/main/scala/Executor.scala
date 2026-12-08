import java.time.LocalDate

object Executor:
  def execute(s: AppState, cmd: Command): Either[AppError, AppState] = cmd match
    // Дела
    case c: Command.AddTask => Domain.addTask(s, c).map(_ => s)
    case c: Command.EditTask => Domain.editTask(s, c.id, c.updates).map(_ => s)
    case c: Command.DeleteTask => Domain.deleteTask(s, c.id).map(_ => s)
    case c: Command.CancelTask => Domain.cancelTask(s, c.id).map(_ => s)
    case c: Command.MarkProgress =>
      Domain.markProgress(s, c.id, c.delta).map { _ =>
        val today = LocalDate.now()
        (s.periodStart, s.periodEnd) match
          case (Some(ps), Some(pe)) if !today.isBefore(ps) && !today.isAfter(pe) =>
            Domain.buildPlanFrom(s, if today.isBefore(ps) then ps else today)
            s
          case _ => s
      }

    // Регулярные занятия
    case c: Command.AddRoutine => Domain.addRoutine(s, c).map(_ => s)
    case c: Command.ToggleRoutine => Domain.toggleRoutine(s, c.name).map(_ => s)

    // Занятые интервалы
    case c: Command.AddBusy =>
      Domain.addBusy(s, c).map { _ =>
        if s.periodStart.isDefined && s.periodEnd.isDefined then
          Domain.buildPlan(s)
        s
      }

    // Период / резервы / режим
    case c: Command.SetPeriod =>
      Domain.setPeriod(s, c.start, c.end); Right(s)
    case Command.BuildPlan | Command.RebuildPlan =>
      Domain.buildPlan(s).map(_ => s)
    case c: Command.SetDailyReserve =>
      Domain.setDailyReserve(s, c.hours).map(_ => s)
    case c: Command.SetReserveBeforeDeadline =>
      Domain.setReserveBeforeDeadline(s, c.days).map(_ => s)
    case c: Command.ChooseMode =>
      Domain.chooseMode(s, c.mode); Right(s)

    // Недоступный день
    case c: Command.MarkUnavailable =>
      Domain.markUnavailable(s, c.day)
      (s.periodStart, s.periodEnd) match
        case (Some(ps), Some(pe)) if !c.day.isBefore(ps) && !c.day.isAfter(pe) =>
          Domain.buildPlanFrom(s, c.day).map(_ => s)
        case _ => Right(s)

    // Отчёт
    case c: Command.SaveReport =>
      saveReport(s, c.name).map(_ => s)

    // Сохранение состояния
    case Command.SaveState =>
      StateStore.save(s, s.config.stateFile).map(_ => s)

    // Перезагрузка конфигурации
    case Command.ReloadConfig =>
      ConfigLoader.load("config.json").flatMap { cfg =>
        val errs = Validation.validateConfig(cfg)
        if errs.nonEmpty then Left(AppError.ConfigValidationErrors(errs.toList))
        else { applyConfig(s, cfg); Right(s) }
      }

    // Сброс
    case Command.ResetState =>
      resetState(s); Right(s)

    // Выход
    case Command.Exit => Left(AppError.ExitRequested)

    // Команды только для отображения — состояние не меняют
    case Command.ShowTasks | Command.ShowRoutines | Command.ShowBusy |
         Command.ShowReserves | Command.ShowOverload |
         _: Command.ShowDailyBudget | _: Command.ViewDay | _: Command.ViewWeek |
         Command.ViewAll | _: Command.ViewTaskSchedule => Right(s)

