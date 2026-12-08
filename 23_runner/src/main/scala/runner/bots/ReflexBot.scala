package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case nextSlice :: _ =>
        val lane = observation.hero.lane
        val hasLow  = nextSlice.hasObstacleAt(lane, Height.Low)
        val hasMid  = nextSlice.hasObstacleAt(lane, Height.Mid)
        val hasHigh = nextSlice.hasObstacleAt(lane, Height.High)

        (hasLow, hasMid, hasHigh) match
          case (false, false, _) =>
            Action.KeepRunning

          case (false, true, _) =>
            Action.Duck

          case (true, _, false) =>
            Action.Jump

          case (true, _, true) =>
            val canGoLeft  = lane.left.exists(l => BotPhysics.isSafeAt(nextSlice, l, Stance.Running))
            val canGoRight = lane.right.exists(l => BotPhysics.isSafeAt(nextSlice, l, Stance.Running))
            if canGoLeft then Action.MoveLeft
            else if canGoRight then Action.MoveRight
            else Action.KeepRunning