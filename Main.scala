import scala.collection.mutable.ArrayBuffer
import java.time.LocalDate
import scala.concurrent.{Await, ExecutionContext}
import scala.concurrent.duration._

implicit val ec: ExecutionContext = ExecutionContext.global

object Main {

  def main(args: Array[String]): Unit = {
    // val ksuFactory: UniversityFactory = new KhersonUniversityFactory()

    // val ksuData: DataList = DataList.createFromFactory(ksuFactory)

    // ksuData.printAll()

    val ksuFactory: UniversityFactory = new KhersonUniversityFactory()
    val ksuDataFuture = DataList.createFromFactoryAsync(
      factory = ksuFactory,
      teachersCount = 10,
      studentsCount = 100
    )
    val ksuData: DataList = Await.result(ksuDataFuture, 10.seconds)
    
    ksuData.printAll()

    val sim = new TimeSimulation(
      startDate = LocalDate.of(2026, 11, 26),
      endDate = LocalDate.of(2026, 12, 10),
      delayMs = 200
    )

    // Цикл симуляції
    sim.run { day =>
      println(s"\n[${day.formattedDate} | ${day.dayName}]")

      if (day.isWeekend) {
        println("  -> Вихідний день.")
      } else {
        ksuData.conductLessons(day.dayOfWeek)
      }
    }

// Перевірка спроможності сплати курса
// ==========================================

    // 1. Ініціалізація біржі фіатом та початковим пулом токенів KSU
    val initialReserve = new Token(10000.0, ksuFactory.defaultTokenSymbol)
    Exchange.init(fiat = 500000.0, token = initialReserve)

    println(f"Початковий стан біржі:")
    println(f"  Фіат: ${Exchange.getFiatBalance}%.2f UAH")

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
        cantAfford.foreach {
          student =>
            val shortage = teacher.coursePrice.Amount - student.token.Amount
            println(
              f"    - ${student.name}: баланс ${student.token.Amount}%.2f (не вистачає $shortage%.2f)"
            )

          try {
            val tokensToBuy = new Token(
              teacher.coursePrice.Amount - student.token.Amount,
              student.token.Symb
            )

            Exchange.buy(tokensToBuy)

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

            println(
              f"Залишок токенів на біржі: ${Exchange.getTokenBalance}%.2f"
            )
          } catch {
            case ex: Exception =>
              println(s"Помилка операції на біржі: ${ex.getMessage}")
          }
        }
      }
    }

    println(f"Стан біржі після sell:")
    println(f"  Фіат: ${Exchange.getFiatBalance}%.2f UAH")
    println(
      f"  Токени: ${Exchange.getTokenBalance}%.2f ${ksuFactory.defaultTokenSymbol}"
    )
    println(f"  Нова ціна токена: ${Exchange.getTokenPrice()}%.4f UAH")
    println("\n")
    println("\n================================================")
    println("\n")

// ========================================== Експеримент Case class ==========================================
    // var ad1 =  Address(country = "ethiopia",city = "Lalibela")
    // var ad2 = Address(country = "ethiopia",city = "Lalibela")
    // println(ad1.country)
    // println(ad1.toString)
    // println(ad1.hashCode())
    // println(ad1 == ad2)

    // //Рівність за значенням
    // val a1 = new Address(country = "ethiopia",city = "Lalibela")
    // val a2 = new Address(country = "ethiopia",city = "Lalibela")
    // println(a1 == a2)

    // val b1 = Address_(country = "ethiopia",city = "Lalibela")
    // val b2 = Address_(country = "ethiopia",city = "Lalibela")
    // println(b1 == b2)

    // val set1 = Set(new Address(country = "ethiopia",city = "Lalibela"), new Address(country = "ethiopia",city = "Lalibela"))
    // println(set1.size)         //  — «дублікати» не схлопнулися
    // set1.foreach(a => println(s"${System.identityHashCode(a)} -> $a"))

    // val set2 = Set(Address_("UA", "Kyiv"), Address_("UA", "Kyiv"))
    // println(set2.size)         //  — «дублікати» не схлопнулися
    // set2.foreach(a => println(s"${System.identityHashCode(a)} -> $a"))

    // // Address:
    val a = Address("UA", "Kyiv")
    // val aMoved = new Address(a.country, "Lviv")

    // // Address_:
    // val b = Address_("UA", "Kyiv")
    // val bMoved = b.copy(city = "Lviv")

    // // Address — только через приведение типа
    a match {
      case x: Address => s"${x.city}"
    }
    val b = Address("UA", "Kyiv")

    // // Address_ — полноценный extractor
    // b match {
    //   case Address_(country, city) => s"$city, $country"
    // }

// ==========================================

  }
}
