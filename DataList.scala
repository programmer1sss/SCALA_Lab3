import scala.collection.mutable.ArrayBuffer
import scala.util.Random
import java.time.DayOfWeek
import scala.concurrent.{ExecutionContext, Future}

class DataList {
  private val _teachers: ArrayBuffer[Teacher] = ArrayBuffer.empty[Teacher]
  private val _students: ArrayBuffer[Student] = ArrayBuffer.empty[Student]

  def addStudent(s: Student): Unit = _students += s
  def addStudents(students: Seq[Student]): Unit = _students ++= students
  def students: List[Student] = _students.toList

  def distributeStudentsRandomly(): Map[Teacher, List[Student]] = {
    require(_teachers.nonEmpty, "Немає викладачів")
    require(_students.nonEmpty, "Немає студентів")

    val shuffled = Random.shuffle(_students.toList)
    val perTeacher = math.ceil(shuffled.size.toDouble / _teachers.size).toInt
    val groups = shuffled.grouped(perTeacher).toList

    // Кожному викладачу — свою групу (або Nil, якщо груп не вистачило)
    _teachers
      .zipAll(groups, _teachers.head, Nil)
      .map { case (t, group) =>
        group.foreach(t.addStudent)
        t -> t.students
      }
      .toMap
  }

  // ===== Додавання / видалення викладачів =====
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

  // ===== Пошук викладачів за містом =====
  def findTeachersByCity(city: String): List[Teacher] =
    _teachers.filter(_.address.city.equalsIgnoreCase(city)).toList

  // ===== Сума студентів у всіх викладачів =====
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
    val limit = Random.nextInt(10) + 1
    val token = new Token(0, "MP").randomize()
    val coursePrice = new Token(Random.nextInt(91) + 10, token.Symb)

    new Teacher(name, age, token, city, salary, limit, coursePrice)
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

  // Проведення занять викладачами, у яких сьогодні робочий день за розкладом
  def conductLessons(dayOfWeek: DayOfWeek, bonusAmount: Double = 2.0): Unit = {
    val activeTeachers = _teachers.filter(_.teachesOn(dayOfWeek))

    if (activeTeachers.isEmpty) {
      println("  -> Сьогодні за розкладом пар немає.")
    } else {
      activeTeachers.foreach { teacher =>
        println(
          s"  -> Викладач ${teacher.name} проводить заняття (дні: ${teacher.teachingDaysFormatted}):"
        )
        if (teacher.students.isEmpty) {
          println("     (у викладача немає студентів)")
        } else {
          teacher.students.foreach { student =>
            val newGrade = student.receiveRandomGrade()
            if (newGrade == 5) {
              student.addTokens(bonusAmount)
              println(
                f"     + ${student.name}: отримав оцінку $newGrade (сер. ${student.averageGrade}%.2f) -> бонус +$bonusAmount%.1f токени (баланс: ${student.token.Amount}%.2f)"
              )
            } else if (newGrade == 4) {
              student.addTokens(bonusAmount/2)
              println(
                f"     + ${student.name}: отримав оцінку $newGrade (сер. ${student.averageGrade}%.2f) -> бонус +${bonusAmount / 2}%.1f токени (баланс: ${student.token.Amount}%.2f)"
              )
            }else if (newGrade == 2) {
              student.removeTokens(bonusAmount/2)
              println(
                f"     + ${student.name}: отримав оцінку $newGrade (сер. ${student.averageGrade}%.2f) -> бонус -${bonusAmount / 2}%.1f токени (баланс: ${student.token.Amount}%.2f)"
              ) 
              }else if (newGrade == 1) {
              student.removeTokens(bonusAmount)
              println(
                f"     + ${student.name}: отримав оцінку $newGrade (сер. ${student.averageGrade}%.2f) -> бонус -${bonusAmount}%.1f токени (баланс: ${student.token.Amount}%.2f)"
              ) 
              }

            }
          }
        }
      }
    }
  }


object DataList {
  def createFromFactory(
      factory: UniversityFactory,
      teachersCount: Int = 4,
      studentsCount: Int = 15
  ): DataList = {
    val dataList = new DataList()
    val teachers =
      (1 to teachersCount).map(id => factory.createTeacher(id)).toList
    val students =
      (1 to studentsCount).map(id => factory.createStudent(id)).toList

    if (teachers.nonEmpty) {
      val shuffledStudents = scala.util.Random.shuffle(students)
      val perTeacher =
        math.ceil(shuffledStudents.size.toDouble / teachers.size).toInt
      val studentChunks = shuffledStudents.grouped(perTeacher).toList

      teachers.zip(studentChunks).foreach { case (teacher, chunk) =>
        chunk.foreach(s => teacher.addStudent(s))
      }
    }

    teachers.foreach(t => dataList.add(t))
    dataList
  }

  def createFromFactoryAsync(
      factory: UniversityFactory,
      teachersCount: Int = 10,
      studentsCount: Int = 100
  )(implicit ec: ExecutionContext): Future[DataList] = {
    val parallelism = Runtime.getRuntime.availableProcessors()
    val studentChunkSize =
      math.max(1, math.ceil(studentsCount.toDouble / parallelism).toInt)

    val teachersFuture: Future[List[Teacher]] = Future {
      (1 to teachersCount).map(id => factory.createTeacher(id)).toList
    }

    val studentsFuture: Future[List[Student]] = Future
      .traverse((1 to studentsCount).grouped(studentChunkSize).toList) { range =>
        Future {
          range.map(id => factory.createStudent(id)).toList
        }
      }
      .map(_.flatten)

    for {
      teachers <- teachersFuture
      students <- studentsFuture
    } yield {
      val dataList = new DataList()
      if (teachers.nonEmpty) {
        val shuffledStudents = scala.util.Random.shuffle(students)
        val perTeacher =
          math.ceil(shuffledStudents.size.toDouble / teachers.size).toInt
        val studentChunks = shuffledStudents.grouped(perTeacher).toList

        teachers.zip(studentChunks).foreach { case (teacher, chunk) =>
          chunk.foreach(s => teacher.addStudent(s))
        }
      }
      teachers.foreach(dataList.add)
      dataList
    }
  }
}
