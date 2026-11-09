import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class DataList {
  private val _teachers: ArrayBuffer[Teacher] = ArrayBuffer.empty[Teacher]
  private var _students: List[Student] = Nil

  def distributeStudentsRandomly(): Map[Teacher, List[Student]] = {
    require(_teachers.nonEmpty, "Немає викладачів")
    require(_students.nonEmpty, "Немає студентів")

    val shuffled = Random.shuffle(_students)
    val perTeacher = math.ceil(_students.size.toDouble / _teachers.size).toInt
    val groups = shuffled.grouped(perTeacher).toList

    // кожному викладачу — свою групу (або Nil, якщо груп не вистачило)
    _teachers
      .zipAll(groups, _teachers.head, Nil)
      .map { case (t, group) => t -> group } // ключ = сам викладач
      .toMap
  }
  // ===== Додавання / видалення =====
  def add(t: Teacher): Unit = _teachers += t

  def remove(t: Teacher): Boolean = {
    val idx = _teachers.indexOf(t)
    if (idx >= 0) { _teachers.remove(idx); true }
    else false
  }

  def all: List[Teacher] = _teachers.toList

  // ===== Виведення =====
  def printAll(): Unit = {
    if (_teachers.isEmpty) println("Список викладачів порожній")
    else
      _teachers.foreach { t =>
        t.show()
        println("-" * 40)
      }
  }

  // ===== 3. Пошук викладачів за містом =====
  def findTeachersByCity(city: String): List[Teacher] =
    _teachers.filter(_.address.city.equalsIgnoreCase(city)).toList

  // ===== 4. Сума студентів у всіх викладачів =====
  def totalStudentAssignments: Int =
    _teachers.map(_.students.size).sum

  // ===== Інші пошуки / сортування =====
  def findByName(name: String): List[Teacher] =
    _teachers.filter(_.name.equalsIgnoreCase(name)).toList

  def findByMinSalary(min: Double): List[Teacher] =
    _teachers.filter(_.salary >= min).toList

  def sortedByName: List[Teacher] = _teachers.sortBy(_.name).toList
  def sortedByAge: List[Teacher] = _teachers.sortBy(_.age).toList
  def sortedBySalaryDesc: List[Teacher] = _teachers.sortBy(-_.salary).toList

  def randomTeacher(id: Int, cities: List[Address]): Teacher = {
    val firstNames = List(
      "Ruslan",
      "Oksana",
      "Petro",
      "Iryna",
      "Andrii",
      "Sofiia",
      "Taras",
      "Lesia",
      "Bohdan",
      "Olena"
    )
    val name = firstNames(Random.nextInt(firstNames.size)) + s"_$id"
    val age = Random.nextInt(60 - 25) + 25
    val city = cities(Random.nextInt(cities.size))
    val salary = (Random.nextInt(30) + 10) * 1000.0
    val exp = Random.nextInt(35)
    val token = new Token(0, "MP")
    token.randomize()
    val coursePrice = new Token(Random.nextInt(91) + 10, token.Symb)

    new Teacher(name, age, token, city, salary, exp, coursePrice)
  }

  def generateTeachers(n: Int, cities: List[Address]): List[Teacher] =
    (1 to n).map(i => randomTeacher(i, cities)).toList

  def +(t: Teacher): DataList = {
    this.add(t)
    this
  }

  def -(t: Teacher): DataList = {
    this.remove(t)
    this
  }

  def allStudents: ArrayBuffer[Student] =
    ArrayBuffer.from(_teachers.flatMap(_.students)).distinct

}
