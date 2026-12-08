import scala.collection.mutable.ArrayBuffer
import scala.util.Random
import java.time.DayOfWeek
import java.time.format.TextStyle
import java.util.Locale

class Teacher(
    name: String,
    age: Int,
    token: Token,
    address: Address,
    private var _salary: Double,
    private val _studentLimit: Int,
    private var _coursePrice: Token,
    val teachingDays: Set[DayOfWeek] = Teacher.randomTeachingDays()
) extends Human(name, age, token, address) {

  private val _students: ArrayBuffer[Student] = ArrayBuffer.empty[Student]

  // ===== Гетери =====
  def salary: Double = _salary
  def studentLimit: Int = _studentLimit
  def students: List[Student] = _students.toList
  def coursePrice: Token = _coursePrice

  // ===== Сетери =====
  def salary_=(s: Double): Unit = {
    require(s >= 0, s"Зарплата не може бути від'ємною: $s")
    _salary = s
  }

  def coursePrice_=(cp: Token): Unit = {
    require(cp.Amount >= 0, "Вартість курсу не може бути від'ємною")
    _coursePrice = cp
  }

  // ===== Додавання (з перевіркою дубліката за посиланням) =====
  def addStudent(s: Student): Boolean = {
    if (_students.exists(_ eq s)) {
      println(s"Студент ${s.name} вже доданий до $name")
      false
    } else if (_students.size >= _studentLimit) {
      println(s"Ліміт студентів ($_studentLimit) вичерпано для $name")
      false
    } else {
      _students += s
      true
    }
  }

  // ===== Видалення =====
  def removeStudent(s: Student): Boolean = {
    val idx = _students.indexOf(s)
    if (idx >= 0) { _students.remove(idx); true }
    else false
  }

  def clearStudents(): Unit = _students.clear()

  def teachingDaysFormatted: String = {
    val ukLocale = Locale.forLanguageTag("uk-UA")
    teachingDays.toList
      .sortBy(_.getValue) // Сортуємо від понеділка до п'ятниці
      .map(_.getDisplayName(TextStyle.FULL, ukLocale))
      .mkString(", ")
  }

  // ===== 1. Пошук студентів за групою =====
  def findStudentsByGroup(group: String): List[Student] =
    _students.filter(_.group == group).toList

  // ===== 2. Середня оцінка =====
  def averageEstimation: Option[Double] =
    if (_students.isEmpty) None
    else Some(_students.map(_.grade.toDouble).sum / _students.size)

  // ===== Виведення інформації =====
  override def show(): Unit = {
    super.show()
    println(s"Зарплата:  $salary")
    println(s"Ліміт:     $studentLimit")
    println(s"Студентів: ${_students.size}")
    println(s"Токенів:   $token")
    println(s"Вартість курсу: $coursePrice")
    println(s"Дні викладання: $teachingDaysFormatted")

    if (_students.nonEmpty) {
      println("Список студентів:")
      _students.foreach(s =>
        println(s"  - ${s.name} (група ${s.group}, оцінка ${s.grade}, токен ${s.tokenInfo})")
      )
    }
  }

  def randomTeacher(id: Int, cities: List[Address]): Teacher = {
    val firstNames = List(
      "Ruslan", "Oksana", "Petro", "Iryna", "Andrii",
      "Sofiia", "Taras", "Lesia", "Bohdan", "Olena"
    )
    val name = firstNames(Random.nextInt(firstNames.size)) + s"_$id"
    val age = Random.nextInt(60 - 25) + 25
    val city = cities(Random.nextInt(cities.size))
    val salary = (Random.nextInt(30) + 10) * 1000.0
    val generatedLimit = Random.nextInt(10) + 1
    val token = new Token(0, "UAH").randomize()
    val coursePrice = new Token(Random.nextInt(91) + 10, token.Symb)

    new Teacher(name, age, token, city, salary, generatedLimit, coursePrice)
  }

  def generateTeachers(n: Int, cities: List[Address]): List[Teacher] =
    (1 to n).map(i => randomTeacher(i, cities)).toList

  def teachesOn(day: DayOfWeek): Boolean = teachingDays.contains(day)
}

object Teacher {
  private val Workdays: List[DayOfWeek] = List(
    DayOfWeek.MONDAY,
    DayOfWeek.TUESDAY,
    DayOfWeek.WEDNESDAY,
    DayOfWeek.THURSDAY,
    DayOfWeek.FRIDAY
  )

  def randomTeachingDays(): Set[DayOfWeek] =
    Random.shuffle(Workdays).take(2).toSet

}