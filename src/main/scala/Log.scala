import java.io.{FileWriter, PrintWriter}
import java.time.LocalDateTime
import scala.util.Try

object Log:
  private var path: String = "planner.log"
  private var silent: Boolean = false
  def configure(p: String): Unit =
    path = if p.isEmpty then "planner.log" else p
    silent = false
  def disable(): Unit = silent = true
  def info(msg: String): Unit =
    if !silent then
      Try {
        val w = new PrintWriter(new FileWriter(path, true))
        try w.println(s"${LocalDateTime.now()} $msg") finally w.close()
      }
      ()
  def error(msg: String): Unit = info(s"[ERROR] $msg")
