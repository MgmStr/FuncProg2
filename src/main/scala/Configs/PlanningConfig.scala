package Configs

case class PlanningConfig(
                           dayStart: String,
                           dayEnd: String,
                           maximumTaskHoursPerDay: Int,
                           minimumTaskBlockMinutes: Int,
                           maximumTaskBlockMinutes: Int,
                           breakAfterMinutes: Int,
                           breakDurationMinutes: Int,
                           dailyReserveMinutes: Int,
                           deadlineReserveDays: Int)
