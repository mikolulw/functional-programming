package meterlog

/** Помилки парсингу та бізнес-валідації */
enum ParseError:
  case EmptyLine(lineNumber: Int)
  case MalformedColumns(lineNumber: Int, expected: Int, actual: Int, raw: String)
  case UnknownEventCode(lineNumber: Int, code: String)
  case InvalidNumberFormat(lineNumber: Int, field: String, rawValue: String)
  case NonPositiveValue(lineNumber: Int, field: String, value: Double)

/** Smart Constructor для позитивних кВт·год */
opaque type PositiveKwh = Double
object PositiveKwh:
  def fromString(raw: String, lineNumber: Int, field: String = "kwh"): Either[ParseError, PositiveKwh] =
    val trimmed = raw.trim
    trimmed.toDoubleOption match
      case None =>
        Left(ParseError.InvalidNumberFormat(lineNumber, field, raw))
      case Some(v) if v.isNaN || v.isInfinite =>
        Left(ParseError.InvalidNumberFormat(lineNumber, field, raw))
      case Some(v) if v <= 0.0 =>
        Left(ParseError.NonPositiveValue(lineNumber, field, v))
      case Some(v) =>
        Right(v)

  extension (k: PositiveKwh)
    def value: Double = k

/** Smart Constructor для позитивних грошових сум */
opaque type PositiveMoney = Double
object PositiveMoney:
  def fromString(raw: String, lineNumber: Int, field: String = "amount"): Either[ParseError, PositiveMoney] =
    val trimmed = raw.trim
    trimmed.toDoubleOption match
      case None =>
        Left(ParseError.InvalidNumberFormat(lineNumber, field, raw))
      case Some(v) if v.isNaN || v.isInfinite =>
        Left(ParseError.InvalidNumberFormat(lineNumber, field, raw))
      case Some(v) if v <= 0.0 =>
        Left(ParseError.NonPositiveValue(lineNumber, field, v))
      case Some(v) =>
        Right(v)

  extension (m: PositiveMoney)
    def value: Double = m

/** Події згідно з варіантом */
enum MeterEvent:
  case DayUsage(kwh: PositiveKwh)
  case NightUsage(kwh: PositiveKwh)
  case Payment(amount: PositiveMoney)
  case Subsidy(amount: PositiveMoney)

/** Фінансовий стан абонента */
enum FinancialStatus:
  case Overpayment(amount: Double)
  case Debt(amount: Double)
  case Settled

/** Запис про пікове споживання */
case class PeakUsage(eventIndex: Int, zone: String, kwh: Double)

/** Стан системи після згортання журналу подій */
case class MeterState(
                       baseTariff: Double = 4.32,
                       nightTariffFactor: Double = 0.5,
                       dayKwh: Double = 0.0,
                       nightKwh: Double = 0.0,
                       paidTotal: Double = 0.0,
                       subsidyTotal: Double = 0.0,
                       processedEventsCount: Int = 0,
                       peakUsage: Option[PeakUsage] = None
                     ):
  /** 1. Загальна нарахована вартість спожитої енергії */
  def totalAccruedCost: Double =
    dayKwh * baseTariff + nightKwh * (baseTariff * nightTariffFactor)

  /** Загальна сума надходжень */
  def totalCredited: Double =
    paidTotal + subsidyTotal

  /** Чистий баланс */
  def netBalance: Double =
    totalCredited - totalAccruedCost

  /** 2. Поточний фінансовий стан абонента */
  def financialStatus: FinancialStatus =
    val diff = netBalance
    if math.abs(diff) < 1e-6 then FinancialStatus.Settled
    else if diff > 0 then FinancialStatus.Overpayment(diff)
    else FinancialStatus.Debt(-diff)

  /** 3. Частка нічного споживання у загальному обсязі у % */
  def nightConsumptionSharePercent: Double =
    val total = dayKwh + nightKwh
    if total <= 0.0 then 0.0
    else (nightKwh / total) * 100.0

   /** 4. Перевірка інваріанта: усі накопичувачі невід'ємні, немає NaN/Infinity, частка ночі в межах [0, 100]. */
  def satisfiesInvariant: Boolean =
    !dayKwh.isNaN && !nightKwh.isNaN && !paidTotal.isNaN && !subsidyTotal.isNaN &&
      dayKwh >= 0.0 && nightKwh >= 0.0 && paidTotal >= 0.0 && subsidyTotal >= 0.0 &&
      nightConsumptionSharePercent >= 0.0 && nightConsumptionSharePercent <= 100.0001