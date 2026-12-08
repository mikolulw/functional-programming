package runner.bots

import runner.*

class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  private val candidateActions: List[Action] =
    List(Action.KeepRunning, Action.MoveLeft, Action.MoveRight, Action.Jump, Action.Duck)

  override def decide(observation: Observation): Action =
    val slices = observation.upcoming
    if slices.isEmpty then
      Action.KeepRunning
    else
      val budget = observation.timeBudgetNanos
      val lane = observation.hero.lane

      if budget < 12_000L then
        fastSafeFallback(lane, slices.head)
      else
        val maxDepth =
          if budget < 60_000L then 2
          else if budget < 500_000L then 3
          else 4

        val horizon = slices.take(maxDepth)
        val validActions = candidateActions.filter { act =>
          BotPhysics.isWithinBounds(lane, act) && BotPhysics.isActionSafe(lane, act, horizon.head)
        }

        if validActions.isEmpty then
          Action.KeepRunning
        else
          validActions.maxBy { firstAct =>
            val (l1, s1) = BotPhysics.nextState(lane, firstAct)
            val immediateScore =
              100 +
                BotPhysics.coinsCollectedAt(horizon.head, l1, s1) * 5 +
                (if l1 == Lane.Center then 2 else 0)
            immediateScore + evaluateFuture(l1, horizon.tail)
          }

  private def evaluateFuture(currentLane: Lane, remainingSlices: List[TunnelSlice]): Int =
    remainingSlices match
      case Nil => 0
      case slice :: tail =>
        val bestContinuation = candidateActions.foldLeft(-10_000) { (bestSoFar, act) =>
          if !BotPhysics.isWithinBounds(currentLane, act) then bestSoFar
          else
            val (nextLane, nextStance) = BotPhysics.nextState(currentLane, act)
            if !BotPhysics.isSafeAt(slice, nextLane, nextStance) then bestSoFar
            else
              val stepReward =
                100 +
                  BotPhysics.coinsCollectedAt(slice, nextLane, nextStance) * 4 +
                  (if nextLane == Lane.Center then 2 else 0)
              val total = stepReward + evaluateFuture(nextLane, tail)
              if total > bestSoFar then total else bestSoFar
        }
        bestContinuation

  private def fastSafeFallback(lane: Lane, nextSlice: TunnelSlice): Action =
    if BotPhysics.isActionSafe(lane, Action.KeepRunning, nextSlice) then Action.KeepRunning
    else if BotPhysics.isActionSafe(lane, Action.Duck, nextSlice) then Action.Duck
    else if BotPhysics.isActionSafe(lane, Action.Jump, nextSlice) then Action.Jump
    else if lane.left.isDefined && BotPhysics.isActionSafe(lane, Action.MoveLeft, nextSlice) then Action.MoveLeft
    else if lane.right.isDefined && BotPhysics.isActionSafe(lane, Action.MoveRight, nextSlice) then Action.MoveRight
    else Action.KeepRunning