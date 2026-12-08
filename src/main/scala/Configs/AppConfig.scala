package Configs

case class AppConfig(
                      logFile: String,
                      stateFile: String,
                      reportDirectory: String,
                      defaultPlanningMode: String,
                      planning: PlanningConfig,
                      priorities: PrioritiesConfig,
                      defaultRoutines: Seq[RoutineConfig])

object AppConfig:
  def default: AppConfig = AppConfig(
    logFile = "planner.log",
    stateFile = "planner-state.json",
    reportDirectory = "reports",
    defaultPlanningMode = "balanced",
    planning = PlanningConfig(
      dayStart = "07:00", dayEnd = "23:30",
      maximumTaskHoursPerDay = 6,
      minimumTaskBlockMinutes = 30, maximumTaskBlockMinutes = 180,
      breakAfterMinutes = 120, breakDurationMinutes = 20,
      dailyReserveMinutes = 60, deadlineReserveDays = 1),
    priorities = PrioritiesConfig(low = 10, normal = 20, high = 30, critical = 40),
    defaultRoutines = Seq(
      RoutineConfig(
        name = "Сон",
        days = Seq("monday","tuesday","wednesday","thursday","friday","saturday","sunday"),
        start = "23:30", end = "07:30",
        durationMinutes = 0, allowedFrom = "", allowedTo = "", minimumBlockMinutes = 0),
      RoutineConfig(
        name = "Питание",
        days = Seq("monday","tuesday","wednesday","thursday","friday","saturday","sunday"),
        start = "", end = "",
        durationMinutes = 180, allowedFrom = "07:00", allowedTo = "22:00",
        minimumBlockMinutes = 30)))

