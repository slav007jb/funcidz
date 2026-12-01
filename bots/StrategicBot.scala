package runner.bots

import runner.*

// стратегический бот: обратное динамическое программирование по графу достижимости
// вершина графа — полоса перед шагом k (стойка не нужна, её полностью задаёт выбранное действие)
// сначала максимизируем длину выживания (ловит ловушки t+1 -> t+2), потом монеты
// глубина поиска подстраивается под timeBudgetNanos (backpressure)
class StrategicBot(seed: Long = 303L) extends CyberBot:

  private val SurviveBonus = 1000 // больше любых монет на горизонте (до 9*30=270), чтобы жизнь всегда была важнее монет

  private val FallbackBonus = 5 // меньше минимальной монеты (10): при равной оценке выбираем безопасный вариант на случай таймаута

  override def name: String = "StrategicBot"

  override def decide(observation: Observation): Action =
    val lane   = observation.hero.lane
    val slices = observation.upcoming.take(Physics.searchDepth(observation.timeBudgetNanos)) // режем горизонт под бюджет времени

    slices match
      case Nil => Action.KeepRunning
      case head :: tail =>
        val future = values(tail) // лучшая суммарная оценка для каждой полосы после первого среза
        Physics.safeActions(head, lane) // рассматриваем только выживающие на head действия
          .maxByOption { action =>
            val (target, stance) = Physics.step(lane, action)
            // если следующий тик упадёт по таймауту, движок выполнит KeepRunning — проверяем, не убьёт ли он героя
            val fallbackSafe = tail.headOption.forall(next => Physics.isSafe(next, target, Action.KeepRunning))
            SurviveBonus + Physics.coinGain(head, target, stance) + future(target) +
              (if fallbackSafe then FallbackBonus else 0)
          }
          .getOrElse(Action.KeepRunning) // все действия на head смертельны

  // считаем цену каждой полосы с конца списка срезов (foldRight): в конце пути стартовая оценка 0
  private def values(slices: List[TunnelSlice]): Map[Lane, Int] =
    val start: Map[Lane, Int] = Physics.AllLanes.map(_ -> 0).toMap // базовые значения за горизонтом
    slices.foldRight(start) { (slice, next) =>
      Physics.AllLanes.map { lane =>
        val options = Physics.safeActions(slice, lane).map { action =>
          val (target, stance) = Physics.step(lane, action)
          SurviveBonus + Physics.coinGain(slice, target, stance) + next(target) // шаг жизни + монеты + хвост
        }
        lane -> options.maxOption.getOrElse(0) // безопасных ходов нет — здесь смерть, оценка 0
      }.toMap
    }