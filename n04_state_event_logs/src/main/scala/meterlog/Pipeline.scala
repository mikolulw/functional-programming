package meterlog

import scala.io.Source
import scala.util.Using

case class BatchImportReport(
                              totalLinesRead: Int,
                              validEventsCount: Int,
                              invalidLinesCount: Int,
                              sampleErrors: List[ParseError],
                              finalState: MeterState
                            )

object Pipeline:

  /** Парсинг одного рядка CSV у форматі: event,p1,p2,p3,p4 */
  def parseLine(rawLine: String, lineNumber: Int): Either[ParseError, MeterEvent] =
    if rawLine.trim.isEmpty then
      Left(ParseError.EmptyLine(lineNumber))
    else
      val cols = rawLine.split(",", -1)
      if cols.length != 5 then
        Left(ParseError.MalformedColumns(lineNumber, expected = 5, actual = cols.length, raw = rawLine))
      else
        val eventCode = cols(0).trim
        val p1        = cols(1)

        eventCode match
          case "DAY_USAGE" =>
            PositiveKwh.fromString(p1, lineNumber, "kwh").map(MeterEvent.DayUsage.apply)
          case "NIGHT_USAGE" =>
            PositiveKwh.fromString(p1, lineNumber, "kwh").map(MeterEvent.NightUsage.apply)
          case "PAYMENT" =>
            PositiveMoney.fromString(p1, lineNumber, "amount").map(MeterEvent.Payment.apply)
          case "SUBSIDY" =>
            PositiveMoney.fromString(p1, lineNumber, "amount").map(MeterEvent.Subsidy.apply)
          case other =>
            Left(ParseError.UnknownEventCode(lineNumber, other))

  /** Пакетний розбір рядків через розділення на Left-помилки та Right-події */
  def parseBatch(lines: Iterable[String], skipHeader: Boolean = true): (List[ParseError], List[MeterEvent]) =
    val indexed = lines.zipWithIndex.map { case (line, idx) => (line, idx + 1) }
    val dataLines =
      if skipHeader then indexed.dropWhile { case (line, _) => line.trim.startsWith("event,") }
      else indexed

    dataLines.toList.partitionMap { case (line, lineNum) =>
      parseLine(line, lineNum)
    }

  /** Чистий перехід стану для однієї події */
  def step(state: MeterState, event: MeterEvent): MeterState =
    val nextIdx = state.processedEventsCount + 1
    event match
      case MeterEvent.DayUsage(kwh) =>
        val v = kwh.value
        val newPeak = state.peakUsage match
          case Some(prev) if prev.kwh >= v => Some(prev)
          case _                           => Some(PeakUsage(nextIdx, "DAY_USAGE", v))
        state.copy(
          dayKwh = state.dayKwh + v,
          processedEventsCount = nextIdx,
          peakUsage = newPeak
        )

      case MeterEvent.NightUsage(kwh) =>
        val v = kwh.value
        val newPeak = state.peakUsage match
          case Some(prev) if prev.kwh >= v => Some(prev)
          case _                           => Some(PeakUsage(nextIdx, "NIGHT_USAGE", v))
        state.copy(
          nightKwh = state.nightKwh + v,
          processedEventsCount = nextIdx,
          peakUsage = newPeak
        )

      case MeterEvent.Payment(amount) =>
        state.copy(
          paidTotal = state.paidTotal + amount.value,
          processedEventsCount = nextIdx
        )

      case MeterEvent.Subsidy(amount) =>
        state.copy(
          subsidyTotal = state.subsidyTotal + amount.value,
          processedEventsCount = nextIdx
        )

  /** Згортання послідовності валідних подій у стан системи */
  def foldEvents(events: Iterable[MeterEvent], initial: MeterState = MeterState()): MeterState =
    events.foldLeft(initial)(step)

  /** Повний конвеєр імпорту з CSV-файлу */
  def processCsvFile(filePath: String, initial: MeterState = MeterState()): BatchImportReport =
    Using.resource(Source.fromFile(filePath, "UTF-8")) { source =>
      val lines = source.getLines().toList
      val totalRead = if lines.headOption.exists(_.startsWith("event,")) then lines.size - 1 else lines.size
      val (errors, validEvents) = parseBatch(lines, skipHeader = true)
      val finalState = foldEvents(validEvents, initial)
      BatchImportReport(
        totalLinesRead = totalRead,
        validEventsCount = validEvents.size,
        invalidLinesCount = errors.size,
        sampleErrors = errors.take(5),
        finalState = finalState
      )
    }

@main def runMeterCsvImport(): Unit =
  val path = "generated/variant_22_electricity_meter.csv"
  val report = Pipeline.processCsvFile(path)
  val st = report.finalState

  println("=== Звіт Railway-імпорту CSV (Варіант 22: electricity_meter) ===")
  println(s"Всього рядків даних:      ${report.totalLinesRead}")
  println(s"Валідних подій:           ${report.validEventsCount}")
  println(s"Відхилено (Left):         ${report.invalidLinesCount}")
  println(f"Денне споживання:         ${st.dayKwh}%.3f кВт·год")
  println(f"Нічне споживання:         ${st.nightKwh}%.3f кВт·год")
  println(f"Нарахована вартість:      ${st.totalAccruedCost}%.2f грн")
  println(f"Частка нічного тарифу:    ${st.nightConsumptionSharePercent}%.2f%%")
  println(s"Фінансовий стан:          ${st.financialStatus}")
  println(s"Пікове споживання:        ${st.peakUsage}")
  println(s"Інваріант виконано:       ${st.satisfiesInvariant}")