import java.time.LocalDate

case class TaskUpdates(
                        name: Option[String] = None,
                        description: Option[String] = None,
                        hours: Option[Int] = None,
                        startDate: Option[LocalDate] = None,
                        deadline: Option[LocalDate] = None,
                        priority: Option[String] = None,
                        divisible: Option[Boolean] = None,
                        minBlock: Option[Int] = None)

