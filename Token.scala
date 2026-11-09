import scala.util.Random
import scala.compiletime.uninitialized

class Token(private var _amount: Double, private var _symb: String) {
  def Amount: Double = _amount
  def Symb: String = _symb

  def Token_inf(): String = s"Amount: ${_amount} ${_symb}"

  def +(value: Token): Token = {
    if (this._symb == value.Symb)
      new Token(this._amount + value.Amount, this._symb)
    else
      throw new IllegalArgumentException("Not match token symb!")
  }

  def -(value: Token): Token = {
    if (this._symb == value.Symb && this._amount >= value.Amount)
      new Token(this._amount - value.Amount, this._symb)
    else
      throw new IllegalArgumentException(
        "Not match token symb or insufficient amount!"
      )
  }

  override def toString: String = Token_inf()

  def randomize(): Token = new Token(
    math.round(Random.nextDouble() * 10000) / 100.0,
    this._symb
  )

}

trait Trading {

  /** Продать amount токенов бирже (получить фиат) */
  def sell(amount: Token): Unit

  /** Купить amount токенов у биржи (отдать фиат) */
  def buy(amount: Token): Unit
}

object Exchange extends Trading {
  private var fiat: Double = 0.0
  private var token: Token = new Token(0.0, "UAH")
  private var initialized: Boolean = false

  def init(fiat: Double, token: Token): Unit = {
    if (!initialized) {
      require(fiat > 0, "Начальный объем фиата должен быть положительным")
      require(token.Amount > 0, "Количество токенов должно быть положительным")
      this.fiat = fiat
      this.token = token
      initialized = true
    } else {
      println("Exchange is already initialized!")
    }
  }

  // Цена 1 токена в фиате: фиат / токены
  def getTokenPrice(): Double =
    if (token.Amount == 0.0) 0.0 else fiat / token.Amount

  def getFiatBalance: Double = fiat
  def getTokenBalance: Double = token.Amount

  // Користувач купує у біржі (біржа ВІДДАЄ токени):
  override def buy(arg: Token): Unit = {
    if (!initialized)
      throw new IllegalStateException("Биржа не инициализирована")
    if (this.token.Symb != arg.Symb)
      throw new IllegalArgumentException("Несовместимый символ токена")
    if (this.token.Amount < arg.Amount)
      throw new IllegalArgumentException("Недостаточно токенов на бирже")

    val price = getTokenPrice()
    val totalCost = arg.Amount * price

    // Токени на біржі ЗМЕНШУЮТЬСЯ:
    this.token = this.token - arg
    this.fiat += totalCost
  }

// Користувач продає біржі (біржа ОТРИМУЄ токени):
  override def sell(arg: Token): Unit = {
    if (!initialized)
      throw new IllegalStateException("Биржа не инициализирована")
    if (this.token.Symb != arg.Symb)
      throw new IllegalArgumentException("Несовместимый символ токена")

    val price = getTokenPrice()
    val payout = arg.Amount * price

    if (this.fiat < payout)
      throw new IllegalArgumentException(
        "Недостаточно фиата на бирже для выплаты"
      )

    // Токени на біржі ЗБІЛЬШУЮТЬСЯ:
    this.token = this.token + arg
    this.fiat -= payout
  }
}
