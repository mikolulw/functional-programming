package meter

enum MeterEvent:
  case DayConsumptionRecorded(kwh: Double, period: String)   // 07:00–23:00 (1.0)
  case NightConsumptionRecorded(kwh: Double, period: String) // 23:00–07:00 (0.5)
  case PaymentMade(amount: Double)                           // оплата від абонента
  case SubsidyGranted(amount: Double, provider: String)      // державна субсидія або компенсація

case class ConsumptionRecord(period: String, kwh: Double, isNight: Boolean)

enum FinancialStatus:
  case Overpayment(amount: Double) // переплата
  case Debt(amount: Double)        // заборгованість
  case Settled                     // розраховано в нуль

case class MeterState(
                       baseTariff: Double = 4.32, // базовий денний тариф
                       dayKwh: Double = 0.0,
                       nightKwh: Double = 0.0,
                       paidTotal: Double = 0.0,
                       subsidyTotal: Double = 0.0,
                       records: List[ConsumptionRecord] = Nil
                     ):
  /** 1. Загальна нарахована вартість спожитої енергії */
  def totalAccruedCost: Double =
    val dayCost   = dayKwh * baseTariff
    val nightCost = nightKwh * (baseTariff * 0.5)
    dayCost + nightCost

  /** Загальна сума зарахованих коштів */
  def totalCredited: Double =
    paidTotal + subsidyTotal

  /** Фінансовий баланс (>0 переплата, <0 заборгованість) */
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
    val totalKwh = dayKwh + nightKwh
    if totalKwh <= 0.0 then 0.0
    else (nightKwh / totalKwh) * 100.0

  /** 4. Період із найбільшим піковим споживанням */
  def peakConsumptionPeriod: Option[ConsumptionRecord] =
    records.maxByOption(_.kwh)

object MeterEngine:
  def applyEvent(state: MeterState, event: MeterEvent): Either[String, MeterState] =
    event match
      case MeterEvent.DayConsumptionRecorded(kwh, period) =>
        if kwh <= 0.0 then
          Left(s"Невалідне денне споживання: $kwh кВт·год (має бути >0)")
        else if period.trim.isEmpty then
          Left("Назва періоду споживання не може бути порожньою")
        else
          val record = ConsumptionRecord(period.trim, kwh, isNight = false)
          Right(state.copy(
            dayKwh = state.dayKwh + kwh,
            records = state.records :+ record
          ))

      case MeterEvent.NightConsumptionRecorded(kwh, period) =>
        if kwh <= 0.0 then
          Left(s"Невалідне нічне споживання: $kwh кВт·год (має бути >0)")
        else if period.trim.isEmpty then
          Left("Назва періоду споживання не може бути порожньою")
        else
          val record = ConsumptionRecord(period.trim, kwh, isNight = true)
          Right(state.copy(
            nightKwh = state.nightKwh + kwh,
            records = state.records :+ record
          ))

      case MeterEvent.PaymentMade(amount) =>
        if amount <= 0.0 then
          Left(s"Невалідна сума платежу: $amount грн (має бути >0)")
        else
          Right(state.copy(paidTotal = state.paidTotal + amount))

      case MeterEvent.SubsidyGranted(amount, provider) =>
        if amount <= 0.0 then
          Left(s"Невалідна сума субсидії/компенсації: $amount грн (має бути >0)")
        else if provider.trim.isEmpty then
          Left("Джерело субсидії або компенсації не може бути порожнім")
        else
          Right(state.copy(subsidyTotal = state.subsidyTotal + amount))

  def applyEvents(initial: MeterState, events: Seq[MeterEvent]): Either[String, MeterState] =
    events.foldLeft[Either[String, MeterState]](Right(initial)) { (accEither, event) =>
      accEither.flatMap(currentState => applyEvent(currentState, event))
    }

@main def runMeterDemo(): Unit =
  val events = List(
    MeterEvent.DayConsumptionRecorded(120.0, "2026-12-01 07:00-23:00"),
    MeterEvent.NightConsumptionRecorded(80.0, "2026-12-01 23:00-07:00"),
    MeterEvent.DayConsumptionRecorded(150.0, "2026-12-02 07:00-23:00"),
    MeterEvent.SubsidyGranted(300.0, "Державна субсидія"),
    MeterEvent.PaymentMade(1100.0)
  )

  MeterEngine.applyEvents(MeterState(baseTariff = 4.32), events) match
    case Left(error) =>
      println(s"Помилка обробки подій: $error")
    case Right(finalState) =>
      println("=== Звіт двозонного лічильника (Варіант 22) ===")
      println(f"Денне споживання:         ${finalState.dayKwh}%.2f кВт·год")
      println(f"Нічне споживання:         ${finalState.nightKwh}%.2f кВт·год")
      println(f"Нарахована вартість:      ${finalState.totalAccruedCost}%.2f грн")
      println(f"Частка нічного тарифу:    ${finalState.nightConsumptionSharePercent}%.2f%%")
      println(s"Фінансовий стан:          ${finalState.financialStatus}")
      println(s"Піковий період:           ${finalState.peakConsumptionPeriod}")