import scala.util.Random

trait UniversityFactory {
  def universityName: String
  def defaultTokenSymbol: String
  def allowedAddresses: List[Address]

  // Чотири обов'язкові фабричні методи:
  def createAddress(): Address
  def createToken(minAmount: Double = 10.0, maxAmount: Double = 100.0): Token
  def createStudent(id: Int): Student
  def createTeacher(id: Int): Teacher
}

// 1. Фабрика для Херсонського університету
class KhersonUniversityFactory extends UniversityFactory {
  override val universityName: String = "Херсонський державний університет"
  override val defaultTokenSymbol: String = "KSU"
  override val allowedAddresses: List[Address] = List(
    new Address("Україна", "Херсон"),
    new Address("Україна", "Івано-Франківськ")
  )

  private val firstNames = List(
    "Ruslan", "Oksana", "Petro", "Iryna", "Andrii",
    "Sofiia", "Taras", "Lesia", "Bohdan", "Olena",
    "Mykola", "Kateryna", "Dmytro", "Anna", "Yurii"
  )
  private val lastNames = List(
    "Shevchenko", "Kovalenko", "Bondarenko", "Tkachenko", "Kravchenko",
    "Melnyk", "Boyko", "Kovalchuk", "Oliinyk", "Shevchuk",
    "Polishchuk", "Lysenko", "Marchenko", "Rudenko", "Savchenko",
    "Moroz", "Tkachuk", "Koval", "Hrytsenko", "Danylenko"
  )
  override def createAddress(): Address = {
    allowedAddresses(Random.nextInt(allowedAddresses.size))
  }

  override def createToken(minAmount: Double = 10.0, maxAmount: Double = 100.0): Token = {
    val amount = math.round((Random.nextDouble() * (maxAmount - minAmount) + minAmount) * 100.0) / 100.0
    new Token(amount, defaultTokenSymbol)
  }

  override def createStudent(id: Int): Student = {
    val name = s"Студент ХДУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(25 - 17) + 17
    val group = s"КН-${Random.nextInt(4) + 21}"
    new Student(name, age, createToken(), createAddress(), group)
  }

  override def createTeacher(id: Int): Teacher = {
    val name = s"Викладач ХДУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(60 - 28) + 28
    val salary = (Random.nextInt(25) + 15) * 1000.0
    val limit = Random.nextInt(30) + 3
    val coursePrice: Token = createToken(10.0, 100.0)
    new Teacher(name, age, createToken(50.0, 300.0), createAddress(), salary, limit, coursePrice)
  }
}

// 2. Фабрика для Одеського університету
class OdesaUniversityFactory extends UniversityFactory {
  override val universityName: String = "Одеський національний університет"
  override val defaultTokenSymbol: String = "ONU"
  override val allowedAddresses: List[Address] = List(
    new Address("Україна", "Одеса"),
    new Address("Україна", "Чорноморськ")
  )

  private val firstNames = List(
    "Ruslan", "Oksana", "Petro", "Iryna", "Andrii",
    "Sofiia", "Taras", "Lesia", "Bohdan", "Olena",
    "Mykola", "Kateryna", "Dmytro", "Anna", "Yurii"
  )
  private val lastNames = List(
    "Shevchenko", "Kovalenko", "Bondarenko", "Tkachenko", "Kravchenko",
    "Melnyk", "Boyko", "Kovalchuk", "Oliinyk", "Shevchuk",
    "Polishchuk", "Lysenko", "Marchenko", "Rudenko", "Savchenko",
    "Moroz", "Tkachuk", "Koval", "Hrytsenko", "Danylenko"
  )
  override def createAddress(): Address = {
    allowedAddresses(Random.nextInt(allowedAddresses.size))
  }

  override def createToken(minAmount: Double = 10.0, maxAmount: Double = 100.0): Token = {
    val amount = math.round((Random.nextDouble() * (maxAmount - minAmount) + minAmount) * 100.0) / 100.0
    new Token(amount, defaultTokenSymbol)
  }

  override def createStudent(id: Int): Student = {
    val name = s"Студент ОНУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(25 - 17) + 17
    val group = s"ІП-${Random.nextInt(4) + 21}"
    new Student(name, age, createToken(), createAddress(), group)
  }

  override def createTeacher(id: Int): Teacher = {
    val name = s"Викладач ОНУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(60 - 30) + 30
    val salary = (Random.nextInt(30) + 12) * 1000.0
    val limit = Random.nextInt(6) + 4
    val coursePrice: Token = createToken(10.0, 100.0)
    new Teacher(name, age, createToken(40.0, 250.0), createAddress(), salary, limit, coursePrice)
  }
}

// 3. Фабрика для Львівського національного університету
class LvivUniversityFactory extends UniversityFactory {
  override val universityName: String = "Львівський національний університет"
  override val defaultTokenSymbol: String = "LNU"
  override val allowedAddresses: List[Address] = List(
    Address("Україна", "Львів")
  )

   private val firstNames = List(
    "Ruslan", "Oksana", "Petro", "Iryna", "Andrii",
    "Sofiia", "Taras", "Lesia", "Bohdan", "Olena",
    "Mykola", "Kateryna", "Dmytro", "Anna", "Yurii"
  )
  private val lastNames = List(
    "Shevchenko", "Kovalenko", "Bondarenko", "Tkachenko", "Kravchenko",
    "Melnyk", "Boyko", "Kovalchuk", "Oliinyk", "Shevchuk",
    "Polishchuk", "Lysenko", "Marchenko", "Rudenko", "Savchenko",
    "Moroz", "Tkachuk", "Koval", "Hrytsenko", "Danylenko"
  )

  override def createAddress(): Address = {
    allowedAddresses(Random.nextInt(allowedAddresses.size))
  }

  override def createToken(minAmount: Double = 10.0, maxAmount: Double = 100.0): Token = {
    val amount = math.round((Random.nextDouble() * (maxAmount - minAmount) + minAmount) * 100.0) / 100.0
    new Token(amount, defaultTokenSymbol)
  }

  override def createStudent(id: Int): Student = {
    val name = s"Студент ЛНУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(25 - 17) + 17
    val group = s"ІП-${Random.nextInt(4) + 21}"
    new Student(name, age, createToken(), createAddress(), group)
  }

  override def createTeacher(id: Int): Teacher = {
    val name = s"Викладач ЛНУ #$id ${firstNames(Random.nextInt(firstNames.size))} ${lastNames(Random.nextInt(lastNames.size))}"
    val age = Random.nextInt(60 - 30) + 30
    val salary = (Random.nextInt(30) + 12) * 1000.0
    val limit = Random.nextInt(6) + 4
    val coursePrice: Token = createToken(10.0, 100.0)
    new Teacher(name, age, createToken(40.0, 250.0), createAddress(), salary, limit, coursePrice)
  }
}