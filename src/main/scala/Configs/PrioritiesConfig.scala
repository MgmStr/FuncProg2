package Configs

case class PrioritiesConfig(low: Int, normal: Int, high: Int, critical: Int):
  def value(name: String): Option[Int] = name match
    case "низкий" | "low" => Some(low)
    case "средний" | "normal"  => Some(normal)
    case "высокий" | "high" => Some(high)
    case "критический" | "critical" => Some(critical)
    case _ => None
