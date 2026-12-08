import java.util.concurrent.ThreadLocalRandom
import scala.concurrent.{ExecutionContext, Future}
import scala.util.Random

class Generator {
  private val FirstNames = List(
    "Ruslan", "Oksana", "Petro", "Iryna", "Andrii",
    "Sofiia", "Taras", "Lesia", "Bohdan", "Olena",
    "Mykola", "Kateryna", "Dmytro", "Anna", "Yurii"
  )

  private val LastNames = List(
    "Shevchenko", "Kovalenko", "Bondarenko", "Tkachenko", "Kravchenko",
    "Melnyk", "Boyko", "Kovalchuk", "Oliinyk", "Shevchuk",
    "Polishchuk", "Lysenko", "Marchenko", "Rudenko", "Savchenko",
    "Moroz", "Tkachuk", "Koval", "Hrytsenko", "Danylenko"
  )

  private val Countries = List("Україна", "Польща", "Німеччина")

  private val CitiesByCountry = Map(
    "Україна" -> List("Київ", "Львів", "Харків", "Одеса", "Дніпро"),
    "Польща" -> List("Варшава", "Краків", "Гданськ"),
    "Німеччина" -> List("Берлін", "Мюнхен", "Гамбург")
  )

  private val GroupPrefixes = List("КН", "ІП", "ПМ", "СА")

  def randomAddress(): Address = {
    val country = Countries(Random.nextInt(Countries.size))
    val cities = CitiesByCountry(country)
    val city = cities(Random.nextInt(cities.size))
    new Address(country, city)
  }

  val kyiv: Address = new Address("Україна", "Київ")
  val lviv: Address = new Address("Україна", "Львів")
  val kharkiv: Address = new Address("Україна", "Харків")
  val defaultCities: List[Address] = List(kyiv, lviv, kharkiv)

  def randomTeacher(
      id: Int,
      symb: String,
      cities: List[Address] = defaultCities
  ): Teacher = {
    require(cities.nonEmpty, "Потрібен хоча б один Address")

    val name = "Teacher " + FirstNames(Random.nextInt(FirstNames.size)) + " " + LastNames(Random.nextInt(LastNames.size))
    val age = Random.nextInt(60 - 25) + 25 // 25..59
    val city = cities(Random.nextInt(cities.size))
    val salary = (Random.nextInt(30) + 10) * 1000.0 // 10_000..39_000
    val studentLimit = math.min(Random.nextInt(35) / 2, 8) + 1 // 1..8

    val amount = math.round(Random.nextDouble() * 10000) / 100.0
    val token = new Token(amount, symb)
    val coursePrice = new Token(math.round(Random.nextDouble() * 10000) / 100.0, symb)

    new Teacher(name, age, token, city, salary, studentLimit, coursePrice)
  }

  def generateTeachers(
      n: Int,
      symb: String,
      cities: List[Address] = defaultCities
  ): List[Teacher] = {
    require(n >= 0, s"n має бути >= 0, отримано $n")
    (1 to n).map(i => randomTeacher(i, symb, cities)).toList
  }

  def randomStudent(
      id: Int,
      symb: String,
      cities: List[Address] = defaultCities
  ): Student = {
    require(cities.nonEmpty, "Потрібен хоча б один Address")

    val name = "Student " + FirstNames(Random.nextInt(FirstNames.size)) + " " + LastNames(Random.nextInt(LastNames.size))
    val age = Random.nextInt(25 - 17) + 17
    val city = cities(Random.nextInt(cities.size))
    val group = s"${GroupPrefixes(Random.nextInt(GroupPrefixes.size))}-${Random.nextInt(4) + 21}"
    val amount = math.round(Random.nextDouble() * 10000) / 100.0
    val token = new Token(amount, symb)

    new Student(name, age, token, city, group)
  }

  def generateStudents(
      n: Int,
      symb: String,
      cities: List[Address] = defaultCities
  ): List[Student] = {
    require(n >= 0, s"n має бути >= 0, отримано $n")
    (1 to n).map(i => randomStudent(i, symb, cities)).toList
  }

  def assignStudentsRandomly(
      teachers: List[Teacher],
      students: List[Student]
  ): Map[Teacher, Int] = {
    require(teachers.nonEmpty, "Немає викладачів")
    require(students.nonEmpty, "Немає студентів")

    for (t <- teachers) t.clearStudents()

    val shuffled = Random.shuffle(students)
    val perTeacher = math.ceil(students.size.toDouble / teachers.size).toInt

    val chunks = shuffled.grouped(perTeacher).toList
    val added = scala.collection.mutable.Map.empty[Teacher, Int]

    teachers.zipAll(chunks, teachers.head, Nil).foreach { case (t, chunk) =>
      val taken = chunk.count(t.addStudent)
      added(t) = taken
    }

    added.toMap
  }

  def generateTeachersSeeded(
      n: Int,
      seed: Long,
      cities: List[Address] = defaultCities,
      tokenTemplate: Token
  ): List[Teacher] = {
    val rnd = new Random(seed)
    (1 to n).map { i =>
      val name = FirstNames(rnd.nextInt(FirstNames.size)) + s"_$i"
      val age = rnd.nextInt(60 - 25) + 25
      val city = cities(rnd.nextInt(cities.size))
      val salary = (rnd.nextInt(30) + 10) * 1000.0
      val studentLimit = math.min(rnd.nextInt(35) / 2, 8) + 1
      val randomizedAmount = math.round(rnd.nextDouble() * 10000) / 100.0
      val teacherToken = new Token(randomizedAmount, tokenTemplate.Symb)
      val coursePrice = new Token(rnd.nextInt(91) + 10, tokenTemplate.Symb)
      new Teacher(name, age, teacherToken, city, salary, studentLimit, coursePrice)
    }.toList
  }

  def generateStudentsAsync(
      n: Int,
      symb: String,
      cities: List[Address] = defaultCities
  )(implicit ec: ExecutionContext): Future[List[Student]] = {
    require(n >= 0, s"n має бути >= 0, отримано $n")
    if (n == 0) return Future.successful(Nil)

    val parallelism = Runtime.getRuntime.availableProcessors()
    val chunkSize = math.max(1, math.ceil(n.toDouble / parallelism).toInt)
    val ranges = (1 to n).grouped(chunkSize).toList

    Future
      .traverse(ranges) { range =>
        Future {
          range.map(id => randomStudent(id, symb, cities)).toList
        }
      }
      .map(_.flatten)
  }
}