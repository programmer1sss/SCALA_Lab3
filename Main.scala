import scala.collection.mutable.ArrayBuffer

object Main {

  def createUniversityData(factory: UniversityFactory): DataList = {
    val dataList = new DataList()

    // 1. Створення викладачів через фабрику
    val teachersCount = 4
    val teachers =
      (1 to teachersCount).map(id => factory.createTeacher(id)).toList

    // 2. Створення студентів через фабрику
    val studentsCount = 15
    val students =
      (1 to studentsCount).map(id => factory.createStudent(id)).toList

    // 3. Розподіл студентів по викладачах з урахуванням ліміту
    if (teachers.nonEmpty) {
      val shuffledStudents = scala.util.Random.shuffle(students)
      val perTeacher =
        math.ceil(shuffledStudents.size.toDouble / teachers.size).toInt
      val studentChunks = shuffledStudents.grouped(perTeacher).toList

      teachers.zip(studentChunks).foreach { case (teacher, chunk) =>
        chunk.foreach(s => teacher.addStudent(s))
      }
    }

    // 4. Додавання викладачів у колекцію
    teachers.foreach(t => dataList.add(t))

    dataList
  }

  def main(args: Array[String]): Unit = {
    val ksuFactory: UniversityFactory = new KhersonUniversityFactory()
    val onuFactory: UniversityFactory = new OdesaUniversityFactory()
    val lnuFactory: UniversityFactory = new LvivUniversityFactory()

    println(s"=== Створення даних для: ${ksuFactory.universityName} ===")
    val ksuData: DataList = createUniversityData(ksuFactory)
    ksuData.printAll()
    println(
      s"Загальна кількість призначених студентів ХДУ: ${ksuData.totalStudentAssignments}\n"
    )

    println(s"=== Створення даних для: ${onuFactory.universityName} ===")
    val onuData: DataList = createUniversityData(onuFactory)
    onuData.printAll()
    println(
      s"Загальна кількість призначених студентів ОНУ: ${onuData.totalStudentAssignments}\n"
    )

    println(s"=== Створення даних для: ${lnuFactory.universityName} ===")
    val lnuData: DataList = createUniversityData(lnuFactory)
    lnuData.printAll()
    println(
      s"Загальна кількість призначених студентів ЛНУ: ${lnuData.totalStudentAssignments}\n"
    )

    val ksuStudents: ArrayBuffer[Student] = ksuData.allStudents
    println(s"Список студентів ХДУ (${ksuStudents.size}):")
    ksuStudents.foreach(s => println(s"  $s"))

    val allKsuStudents = ksuData.all.flatMap(_.students).distinct
    allKsuStudents.foreach { s =>
      s.addTokens(10.0)
    }

// Перевірка спроможності сплати курса
// ==========================================
    ksuData.all.foreach { teacher =>
      println(
        s"\nПеревірка студентів для: ${teacher.name} (Вартість: ${teacher.coursePrice})"
      )

      val (cantAfford, canAfford) =
        teacher.students.partition(_.token.Amount < teacher.coursePrice.Amount)

      if (cantAfford.isEmpty) {
        println("  Всі студенти можуть оплатити курс.")
      } else {
        println("  Не вистачає токенів:")
        cantAfford.foreach { s =>
          val shortage = teacher.coursePrice.Amount - s.token.Amount
          println(
            f"    - ${s.name}: баланс ${s.token.Amount}%.2f (не вистачає $shortage%.2f)"
          )
        }
      }
    }

    // РОБОТА З БІРЖЕЮ (EXCHANGE)
// ==========================================

    println("\n=== Демонстрація роботи біржі ===")

    // 1. Ініціалізація біржі фіатом та початковим пулом токенів KSU
    val initialReserve = new Token(1000.0, ksuFactory.defaultTokenSymbol)
    Exchange.init(fiat = 50000.0, token = initialReserve)

    println(f"Початковий стан біржі:")
    println(f"  Фіат: ${Exchange.getFiatBalance}%.2f UAH")
    println(
      f"  Токени: ${Exchange.getTokenBalance}%.2f ${ksuFactory.defaultTokenSymbol}"
    )
    println(f"  Ціна токена: ${Exchange.getTokenPrice()}%.4f UAH\n")

    val tokensToSell = new Token(20.0, ksuFactory.defaultTokenSymbol)
    println(
      s"-> Спроба продати біржі ${tokensToSell.Amount} ${tokensToSell.Symb}..."
    )
    Exchange.sell(tokensToSell)

    println(f"Стан біржі після sell:")
    println(f"  Фіат: ${Exchange.getFiatBalance}%.2f UAH")
    println(
      f"  Токени: ${Exchange.getTokenBalance}%.2f ${ksuFactory.defaultTokenSymbol}"
    )
    println(f"  Нова ціна токена: ${Exchange.getTokenPrice()}%.4f UAH")
    println("\n")
    println("\n================================================")
    println("\n")

// ==========================================

    // 1. Ищем студента по имени в ksuData
    val targetName = "Олександр" // часть имени или полное имя
    val maybeStudent: Option[Student] =
      ksuData.allStudents.find(_.name.contains(targetName))

    maybeStudent match {
      case Some(student) =>
        println(s"Знайдено студента: ${student.name}")
        println(s"Поточний стан студента: ${student.tokenInfo}")

        println("\n")
        println("\n================================================")
        println("\n")

        // 2. Определяем токен и сумму покупки
        val tokensToBuy = new Token(15.0, ksuFactory.defaultTokenSymbol)

        try {
          // 3. Биржа продает токен студенту (вызывается Exchange.buy:
          // биржа списывает токен из резерва и получает фиат)
          Exchange.buy(tokensToBuy)

          // 4. Начисляем купленные токены студенту
          student.addTokens(tokensToBuy.Amount)

          println(
            s"Успішно продано ${tokensToBuy.Amount} ${tokensToBuy.Symb} студенту ${student.name}"
          )

          println("\n")
          println("\n================================================")
          println("\n")

          println(s"Оновлений стан токенів: ${student.tokenInfo}")

          println("\n")
          println("\n================================================")
          println("\n")

          println(f"Залишок токенів на біржі: ${Exchange.getTokenBalance}%.2f")
        } catch {
          case ex: Exception =>
            println(s"Помилка операції на біржі: ${ex.getMessage}")
        }

      case None =>
        println(s"Студента з ім'ям '$targetName' не знайдено.")
    }

  }

}
