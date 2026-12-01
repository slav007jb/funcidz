package runner.bots

import runner.*

// жадный бот среди безопасных действий ищет то которое даст больше всего монет
class GreedyBot(seed: Long = 101L) extends CyberBot:

  private val LookAhead = 3 // на сколько срезов вперёд смотрим, чтобы тянуться к полосе с монетами

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane
    observation.upcoming match
      case Nil => Action.KeepRunning // впереди пусто — просто бежим
      case head :: tail =>
        val near = tail.take(LookAhead) // ближайшие срезы после первого
        Physics.safeActions(head, lane) // оставляем только безопасные действия на head
          .maxByOption { action =>
            val (target, stance) = Physics.step(lane, action)
            val now   = Physics.coinGain(head, target, stance)     // монеты, которые возьмём прямо сейчас
            val later = near.map(Physics.laneCoins(_, target)).sum // монеты на этой же полосе дальше
            now * 2 + later                                        // ближайшая монета весит вдвое больше будущих
          }
          .getOrElse(Action.KeepRunning) // безопасных действий нет