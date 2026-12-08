package runner.bots

import runner.*

object BotPhysics:

  def nextState(lane: Lane, action: Action): (Lane, Stance) =
    action match
      case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
      case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
      case Action.Jump        => (lane, Stance.Jumping)
      case Action.Duck        => (lane, Stance.Ducking)
      case Action.KeepRunning => (lane, Stance.Running)

  def isSafeAt(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    stance match
      case Stance.Running =>
        !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
      case Stance.Jumping =>
        !slice.hasObstacleAt(lane, Height.High)
      case Stance.Ducking =>
        !slice.hasObstacleAt(lane, Height.Low)

  def isActionSafe(currentLane: Lane, action: Action, nextSlice: TunnelSlice): Boolean =
    val (targetLane, targetStance) = nextState(currentLane, action)
    isSafeAt(nextSlice, targetLane, targetStance)

  def isWithinBounds(currentLane: Lane, action: Action): Boolean =
    action match
      case Action.MoveLeft  => currentLane.left.isDefined
      case Action.MoveRight => currentLane.right.isDefined
      case _                => true

  def coinsCollectedAt(slice: TunnelSlice, lane: Lane, stance: Stance): Int =
    stance match
      case Stance.Running =>
        slice.coinAt(lane, Height.Low).getOrElse(0) +
          slice.coinAt(lane, Height.Mid).getOrElse(0)
      case Stance.Jumping =>
        slice.coinAt(lane, Height.High).getOrElse(0)
      case Stance.Ducking =>
        slice.coinAt(lane, Height.Low).getOrElse(0)