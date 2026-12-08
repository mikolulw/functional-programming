package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:

  override def name: String = "GreedyBot"

  private val allActions: List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case nextSlice :: tail =>
        val lane = observation.hero.lane

        val safeActions = allActions.filter { act =>
          BotPhysics.isWithinBounds(lane, act) && BotPhysics.isActionSafe(lane, act, nextSlice)
        }

        if safeActions.isEmpty then
          Action.KeepRunning
        else
          val secondSliceOpt = if observation.timeBudgetNanos > 15_000L then tail.headOption else None

          def scoreAction(act: Action): Int =
            val (nextLane, nextStance) = BotPhysics.nextState(lane, act)
            val immediateCoins = BotPhysics.coinsCollectedAt(nextSlice, nextLane, nextStance) * 10
            val nextStepBonus = secondSliceOpt match
              case Some(s2) =>
                val bestFutureCoins =
                  if BotPhysics.isSafeAt(s2, nextLane, Stance.Running) then
                    BotPhysics.coinsCollectedAt(s2, nextLane, Stance.Running)
                  else 0
                bestFutureCoins * 3
              case None => 0
            val centerBonus = if nextLane == Lane.Center then 1 else 0
            immediateCoins + nextStepBonus + centerBonus

          safeActions.maxBy(scoreAction)