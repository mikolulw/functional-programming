package runner.bots

import runner.*

/**
 * Рефлексивний бот (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на чисті патерн-матчинги в Лекції 2.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  private def isLaneClear(lane: Lane, slice: TunnelSlice): Boolean =
    !slice.hasObstacleAt(lane, Height.Low) &&
      !slice.hasObstacleAt(lane, Height.Mid) &&
      !slice.hasObstacleAt(lane, Height.High)

  private def isLanePassable(lane: Lane, slice: TunnelSlice): Boolean =
    val hasLow = slice.hasObstacleAt(lane, Height.Low)
    val hasHigh = slice.hasObstacleAt(lane, Height.High)
    !(hasLow && hasHigh)

  private def chooseSideMove(currentLane: Lane, slice: TunnelSlice): Action =
    val leftOpt = currentLane.left
    val rightOpt = currentLane.right

    if leftOpt.exists(l => isLaneClear(l, slice)) then Action.MoveLeft
    else if rightOpt.exists(l => isLaneClear(l, slice)) then Action.MoveRight
    else if leftOpt.exists(l => isLanePassable(l, slice)) then Action.MoveLeft
    else if rightOpt.exists(l => isLanePassable(l, slice)) then Action.MoveRight
    else if leftOpt.isDefined then Action.MoveLeft
    else if rightOpt.isDefined then Action.MoveRight
    else Action.KeepRunning

  override def decide(observation: Observation): Action =
    val currentLane = observation.hero.lane

    if observation.upcoming.isEmpty then
      Action.KeepRunning
    else
      val nextSlice = observation.upcoming.head

      val hasLow = nextSlice.hasObstacleAt(currentLane, Height.Low)
      val hasMid = nextSlice.hasObstacleAt(currentLane, Height.Mid)
      val hasHigh = nextSlice.hasObstacleAt(currentLane, Height.High)

      if !hasLow && !hasMid && !hasHigh then
        if observation.upcoming.length > 1 then
          val futureSlice = observation.upcoming(1)
          if !isLanePassable(currentLane, futureSlice) then
            chooseSideMove(currentLane, futureSlice)
          else
            Action.KeepRunning
        else
          Action.KeepRunning
      else if !hasLow && !hasMid && hasHigh then
        Action.KeepRunning
      else if !hasLow && hasMid then
        Action.Duck
      else if hasLow && !hasHigh then
        Action.Jump
      else
        chooseSideMove(currentLane, nextSlice)