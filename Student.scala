import scala.util.Random
import scala.collection.mutable.ArrayBuffer

class Student(
    name: String,
    age: Int,
    initialToken: Token,
    address: Address,
    private var _group: String
) extends Human(name, age, initialToken, address) {

  require(_group.trim.nonEmpty, "Група не може бути порожньою")

  private var _grade: Int = 0
  private val _gradesHistory: ArrayBuffer[Int] = ArrayBuffer(_grade)

  def group: String = _group
  def grade: Int = _grade
  def gradesHistory: List[Int] = _gradesHistory.toList
  def tokenInfo: String = this.token.Token_inf()

  def averageGrade: Double =
    if (_gradesHistory.isEmpty) 0.0
    else
      math.round(
        (_gradesHistory.sum.toDouble / _gradesHistory.size) * 100.0
      ) / 100.0

  def group_=(g: String): Unit = {
    require(g.trim.nonEmpty, "Група не може бути порожньою")
    _group = g
  }

  override def show(): Unit = {
    super.show()
    println(s"Група:          $group")
    println(
      s"Остання оцінка: $grade (середня: $averageGrade, всі: ${gradesHistory.mkString(", ")})"
    )
    println(s"Токенів:        ${this.token}")
  }

  override def toString: String =
    s"Student($name, $age, ${address.country}, ${address.city}, $_group, $_grade, ${this.token})"

  def receiveRandomGrade(): Int = {
    val newGrade = Random.nextInt(5) + 1
    _grade = newGrade
    _gradesHistory += newGrade
    newGrade
  }
}
