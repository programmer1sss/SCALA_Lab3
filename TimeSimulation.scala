import java.time.{DayOfWeek, LocalDate}
import java.time.format.{DateTimeFormatter, TextStyle}
import java.util.Locale

class TimeSimulation(
    val startDate: LocalDate,
    val endDate: LocalDate,
    val delayMs: Long = 0L
) {
  require(
    !startDate.isAfter(endDate),
    "Початкова дата не може бути пізніше кінцевої"
  )

  private var _currentDate: LocalDate = startDate
  private val formatter = DateTimeFormatter.ofPattern("dd.MM.yyyy")
  private val ukLocale = Locale.forLanguageTag("uk-UA")

  // Поточна дата та день тижня
  def currentDate: LocalDate = _currentDate
  def dayOfWeek: DayOfWeek = _currentDate.getDayOfWeek
  def dayName: String = dayOfWeek.getDisplayName(TextStyle.FULL, ukLocale)
  def formattedDate: String = _currentDate.format(formatter)

  // Перевірки днів тижня
  def isWeekend: Boolean =
    dayOfWeek == DayOfWeek.SATURDAY || dayOfWeek == DayOfWeek.SUNDAY
  def isMonday: Boolean = dayOfWeek == DayOfWeek.MONDAY
  def isFriday: Boolean = dayOfWeek == DayOfWeek.FRIDAY
  def isWorkday: Boolean = !isWeekend

  // Чи триває ще період симуляції
  def hasNext: Boolean = !_currentDate.isAfter(endDate)

  // Перехід на наступний день
  def nextDay(): Unit = {
    if (delayMs > 0) Thread.sleep(delayMs)
    _currentDate = _currentDate.plusDays(1)
  }

  // Скидання часу на початок
  def reset(): Unit = {
    _currentDate = startDate
  }

  // Універсальний метод запуску циклу з передачею обробника дня
  def run(onDay: TimeSimulation => Unit): Unit = {
    reset()
    println(
      s"\n=== СТАРТ СИМУЛЯЦІЇ (${startDate.format(formatter)} — ${endDate.format(formatter)}) ==="
    )
    while (hasNext) {
      onDay(this)
      nextDay()
    }
    println("\n=== СИМУЛЯЦІЮ ЗАВЕРШЕНО ===")
  }
}
