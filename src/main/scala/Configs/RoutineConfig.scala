package Configs

case class RoutineConfig(
                          name: String,
                          days: Seq[String],
                          start: String,
                          end: String,
                          durationMinutes: Int,
                          allowedFrom: String,
                          allowedTo: String,
                          minimumBlockMinutes: Int)
