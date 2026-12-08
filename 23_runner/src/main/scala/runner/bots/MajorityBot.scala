package runner.bots

import runner.*

class MajorityBot(
                   val strategicBot: CyberBot,
                   val reflexBot: CyberBot,
                   val greedyBot: CyberBot
                 ) extends CyberBot:

  def this(seed: Long = 2026L) = this(
    strategicBot = new StrategicBot(seed + 303L),
    reflexBot = new ReflexBot(seed + 202L),
    greedyBot = new GreedyBot(seed + 101L)
  )

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case nextSlice :: tail =>
        val lane = observation.hero.lane

        if observation.timeBudgetNanos < 50_000L then
          fastZeroAllocDecide(lane, nextSlice, tail.headOption)
        else
          val vStrategic = strategicBot.decide(observation)
          val vReflex    = reflexBot.decide(observation)
          val vGreedy    = greedyBot.decide(observation)
          val prioritizedVotes = List(vStrategic, vReflex, vGreedy)

          val safeVotes = prioritizedVotes.filter { act =>
            BotPhysics.isWithinBounds(lane, act) && BotPhysics.isActionSafe(lane, act, nextSlice)
          }

          if safeVotes.isEmpty then
            fastZeroAllocDecide(lane, nextSlice, tail.headOption)
          else
            val counts = safeVotes.groupBy(identity).view.mapValues(_.size).toMap
            val maxVotes = counts.values.max

            if maxVotes >= 2 then
              counts.find(_._2 == maxVotes).map(_._1).getOrElse(safeVotes.head)
            else
              safeVotes.head

  private def fastZeroAllocDecide(
                                   lane: Lane,
                                   s1: TunnelSlice,
                                   s2Opt: Option[TunnelSlice]
                                 ): Action =
    val runOk   = BotPhysics.isActionSafe(lane, Action.KeepRunning, s1)
    val duckOk  = BotPhysics.isActionSafe(lane, Action.Duck, s1)
    val jumpOk  = BotPhysics.isActionSafe(lane, Action.Jump, s1)
    val leftOk  = lane.left.isDefined && BotPhysics.isActionSafe(lane, Action.MoveLeft, s1)
    val rightOk = lane.right.isDefined && BotPhysics.isActionSafe(lane, Action.MoveRight, s1)

    s2Opt match
      case Some(s2) =>
        if runOk && hasExitOnNext(lane, s2) then Action.KeepRunning
        else if duckOk && hasExitOnNext(lane, s2) then Action.Duck
        else if jumpOk && hasExitOnNext(lane, s2) then Action.Jump
        else if leftOk && hasExitOnNext(lane.left.get, s2) then Action.MoveLeft
        else if rightOk && hasExitOnNext(lane.right.get, s2) then Action.MoveRight
        else firstSafe(runOk, duckOk, jumpOk, leftOk, rightOk)
      case None =>
        firstSafe(runOk, duckOk, jumpOk, leftOk, rightOk)

  private def hasExitOnNext(lane: Lane, s2: TunnelSlice): Boolean =
    BotPhysics.isActionSafe(lane, Action.KeepRunning, s2) ||
      BotPhysics.isActionSafe(lane, Action.Duck, s2) ||
      BotPhysics.isActionSafe(lane, Action.Jump, s2) ||
      (lane.left.isDefined && BotPhysics.isActionSafe(lane, Action.MoveLeft, s2)) ||
      (lane.right.isDefined && BotPhysics.isActionSafe(lane, Action.MoveRight, s2))

  private def firstSafe(
                         runOk: Boolean,
                         duckOk: Boolean,
                         jumpOk: Boolean,
                         leftOk: Boolean,
                         rightOk: Boolean
                       ): Action =
    if runOk then Action.KeepRunning
    else if duckOk then Action.Duck
    else if jumpOk then Action.Jump
    else if leftOk then Action.MoveLeft
    else if rightOk then Action.MoveRight
    else Action.KeepRunning