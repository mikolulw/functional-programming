package meterlog

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import java.io.File
import scala.io.Source
import scala.util.Using

class MeterPipelineSpec extends AnyFlatSpec with Matchers:

  "Pipeline" should "parse valid CSV lines and fold state with 0.5 night factor accurately" in {
    val rawCsv = List(
      "event,p1,p2,p3,p4",
      "DAY_USAGE,10.000,,,",
      "NIGHT_USAGE,20.000,,,",
      "SUBSIDY,30.00,,,",
      "PAYMENT,60.00,,,"
    )

    val (errors, events) = Pipeline.parseBatch(rawCsv)
    errors shouldBe empty
    events should have size 4

    val state = Pipeline.foldEvents(events, MeterState(baseTariff = 4.0))
    state.dayKwh shouldBe (10.0 +- 0.0001)
    state.nightKwh shouldBe (20.0 +- 0.0001)
    state.totalAccruedCost shouldBe (80.0 +- 0.001)
    state.nightConsumptionSharePercent shouldBe ((20.0 / 30.0 * 100.0) +- 0.01)
    state.financialStatus shouldBe FinancialStatus.Overpayment(10.0)
    state.peakUsage shouldBe Some(PeakUsage(2, "NIGHT_USAGE", 20.0))
    state.satisfiesInvariant shouldBe true
  }

  it should "route malformed CSV rows to Left without throwing exceptions" in {
    val dirtyLines = List(
      "event,p1,p2,p3,p4",
      "UNKNOWN_EVENT,10.0,,,",
      "DAY_USAGE,-5.5,,,",
      "PAYMENT,0.0,,,",
      "SUBSIDY,abc,,,",
      "DAY_USAGE,12.0,,",
      "   ",
      "NIGHT_USAGE,8.5,,,"
    )

    val (errors, events) = Pipeline.parseBatch(dirtyLines)
    errors should have size 6
    events should have size 1

    val state = Pipeline.foldEvents(events, MeterState(baseTariff = 4.0))
    state.nightKwh shouldBe (8.5 +- 0.0001)
    state.financialStatus shouldBe FinancialStatus.Debt(17.0)
    state.satisfiesInvariant shouldBe true
  }

  it should "process sample resource CSV and full 500k generated log cleanly" in {
    val sampleLines = Using.resource(Source.fromResource("sample_variant_22.csv"))(_.getLines().toList)
    val (sampleErrors, sampleEvents) = Pipeline.parseBatch(sampleLines)
    sampleEvents should not be empty
    val sampleState = Pipeline.foldEvents(sampleEvents)
    sampleState.satisfiesInvariant shouldBe true

    val fullFile = new File("generated/variant_22_electricity_meter.csv")
    if fullFile.exists() then
      val report = Pipeline.processCsvFile(fullFile.getPath)
      report.totalLinesRead shouldBe 500000
      report.invalidLinesCount should be > 0
      report.validEventsCount should be > 450000
      report.finalState.satisfiesInvariant shouldBe true
      report.finalState.peakUsage.isDefined shouldBe true
  }