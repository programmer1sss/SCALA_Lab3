import scala.util.Random

class Token(private val _amount: Double, private val _symb: String) {
  def Amount: Double = _amount
  def Symb: String = _symb

  def Token_inf(): String = f"Amount: ${_amount}%.2f ${_symb}"

  def +(value: Token): Token = {
    if (this._symb == value.Symb) {
     
      val sum = math.round((this._amount + value.Amount) * 100.0) / 100.0
      new Token(sum, this._symb)
    } else {
      throw new IllegalArgumentException("Символи токенів не збігаються!")
    }
  }

  def -(value: Token): Token = {
    if (this._symb == value.Symb && this._amount >= value.Amount) {
      val diff = math.round((this._amount - value.Amount) * 100.0) / 100.0
      new Token(diff, this._symb)
    } else {
      throw new IllegalArgumentException(
        "Символи токенів не збігаються або недостатньо коштів!"
      )
    }
  }

  override def toString: String = Token_inf()

  def randomize(): Token = new Token(
    math.round(Random.nextDouble() * 10000) / 100.0,
    this._symb
  )
}

trait Trading {
  /** Продати amount токенів біржі (отримати фіат) */
  def sell(amount: Token): Unit

  /** Купити amount токенів у біржі (віддати фіат) */
  def buy(amount: Token): Unit
}

object Exchange extends Trading {
  private var fiat: Double = 0.0
  private var token: Token = new Token(0.0, "UAH")
  private var initialized: Boolean = false

  def init(fiat: Double, token: Token): Unit = {
    if (!initialized) {
      require(fiat > 0, "Початковий обсяг фіату має бути додатним")
      require(token.Amount > 0, "Кількість токенів має бути додатною")
      this.fiat = fiat
      this.token = token
      initialized = true
    } else {
      println("Біржа вже ініціалізована!")
    }
  }

  // Ціна 1 токена у фіаті: фіат / токени
  def getTokenPrice(): Double =
    if (token.Amount == 0.0) 0.0 else fiat / token.Amount

  def getFiatBalance: Double = fiat
  def getTokenBalance: Double = token.Amount

  // Користувач купує у біржі (біржа ВІДДАЄ токени):
  override def buy(arg: Token): Unit = {
    if (!initialized)
      throw new IllegalStateException("Біржу не ініціалізовано")
    if (this.token.Symb != arg.Symb)
      throw new IllegalArgumentException("Несумісний символ токена")
    if (this.token.Amount < arg.Amount)
      throw new IllegalArgumentException("Недостатньо токенів на біржі")

    val price = getTokenPrice()
    val totalCost = arg.Amount * price

    // Токени на біржі ЗМЕНШУЮТЬСЯ:
    this.token = this.token - arg
    this.fiat += totalCost
  }

  // Користувач продає біржі (біржа ОТРИМУЄ токени):
  override def sell(arg: Token): Unit = {
    if (!initialized)
      throw new IllegalStateException("Біржу не ініціалізовано")
    if (this.token.Symb != arg.Symb)
      throw new IllegalArgumentException("Несумісний символ токена")

    val price = getTokenPrice()
    val payout = arg.Amount * price

    if (this.fiat < payout)
      throw new IllegalArgumentException(
        "Недостатньо фіату на біржі для виплати"
      )

    // Токени на біржі ЗБІЛЬШУЮТЬСЯ:
    this.token = this.token + arg
    this.fiat -= payout
  }
}