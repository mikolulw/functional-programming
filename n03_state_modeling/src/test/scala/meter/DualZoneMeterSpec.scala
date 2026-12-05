package meter

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DualZoneMeterSpec extends AnyFlatSpec with Matchers:

  "MeterEngine" should "correctly calculate cost with 0.5 night coefficient and financial debt" in {
    val initial = MeterState(baseTariff = 4.0)
    val events = List(
      MeterEvent.DayConsumptionRecorded(100.0, "День 1 (07:00-23:00)"),
      MeterEvent.NightConsumptionRecorded(100.0, "Ніч 1 (23:00-07:00)"),
      MeterEvent.PaymentMade(450.0)
    )

    val result = MeterEngine.applyEvents(initial, events)
    result.isRight shouldBe true

    val state = result.toOption.get
    state.totalAccruedCost shouldBe (600.0 +- 0.001)
    state.nightConsumptionSharePercent shouldBe (50.0 +- 0.001)
    state.financialStatus shouldBe FinancialStatus.Debt(150.0)
  }

  it should "detect overpayment after subsidy and payment, and find peak consumption period" in {
    val initial = MeterState(baseTariff = 4.0)
    val events = List(
      MeterEvent.DayConsumptionRecorded(50.0, "01.12 День"),
      MeterEvent.NightConsumptionRecorded(150.0, "01.12 Ніч"),
      MeterEvent.DayConsumptionRecorded(50.0, "02.12 День"),
      MeterEvent.SubsidyGranted(300.0, "Компенсація ДТЕК"),
      MeterEvent.PaymentMade(500.0)
    )

    val state = MeterEngine.applyEvents(initial, events).toOption.get
    state.totalAccruedCost shouldBe (700.0 +- 0.001)
    state.nightConsumptionSharePercent shouldBe (60.0 +- 0.001)
    state.financialStatus shouldBe FinancialStatus.Overpayment(100.0)
    state.peakConsumptionPeriod shouldBe Some(ConsumptionRecord("01.12 Ніч", 150.0, isNight = true))
  }

  it should "handle empty initial state safely without division by zero" in {
    val emptyState = MeterState()
    emptyState.totalAccruedCost shouldBe 0.0
    emptyState.nightConsumptionSharePercent shouldBe 0.0
    emptyState.financialStatus shouldBe FinancialStatus.Settled
    emptyState.peakConsumptionPeriod shouldBe None
  }

  it should "reject invalid negative or zero events" in {
    val state = MeterState()

    MeterEngine.applyEvent(state, MeterEvent.DayConsumptionRecorded(-10.0, "День")).isLeft shouldBe true
    MeterEngine.applyEvent(state, MeterEvent.NightConsumptionRecorded(0.0, "Ніч")).isLeft shouldBe true
    MeterEngine.applyEvent(state, MeterEvent.PaymentMade(-50.0)).isLeft shouldBe true
    MeterEngine.applyEvent(state, MeterEvent.SubsidyGranted(0.0, "Субсидія")).isLeft shouldBe true
    MeterEngine.applyEvent(state, MeterEvent.DayConsumptionRecorded(15.0, "   ")).isLeft shouldBe true
  }