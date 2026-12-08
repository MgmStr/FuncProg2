import Configs.AppConfig

import scala.collection.mutable

object Validation:
  def validateConfig(c: AppConfig): Seq[String] =
    val errs = mutable.ArrayBuffer[String]()
    if c.planning.dailyReserveMinutes < 0 then
      errs += "резерв имеет отрицательное значение"
    if c.planning.minimumTaskBlockMinutes > c.planning.maximumTaskBlockMinutes then
      errs += "минимальный блок больше максимального"
    if c.planning.maximumTaskHoursPerDay * 60 < c.planning.minimumTaskBlockMinutes then
      errs += "максимальная дневная нагрузка меньше минимального блока"
    if !Seq("balanced","early","even","раннее","равномерное","сбалансированное")
      .contains(c.defaultPlanningMode) then
      errs += s"неизвестный режим планирования: ${c.defaultPlanningMode}"
    errs.toSeq

  def validateState(s: AppState): Seq[String] =
    val errs = mutable.ArrayBuffer[String]()
    for t <- s.tasks do
      if t.hours <= 0 then errs += s"дело ${t.id}: нулевая или отрицательная трудоёмкость"
      if t.done < 0 then errs += s"дело ${t.id}: отрицательное выполненное время"
      if t.done > t.hours then errs += s"дело ${t.id}: выполнено больше, чем трудоёмкость"
      for { st <- t.startDate; dl <- t.deadline if dl.isBefore(st) }
        errs += s"дело ${t.id}: срок раньше даты начала"
      if !knownPriority(t.priority) then
        errs += s"дело ${t.id}: неизвестный приоритет '${t.priority}'"
    errs.toSeq

