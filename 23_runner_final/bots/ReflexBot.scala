package runner.bots

import runner.*

// рефлексивный бот смотрит только на ближайший срез upcoming.head
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning // если срезов впереди нет — просто бежим
      case Some(slice) => 
        Physics.safeActions(slice, observation.hero.lane).headOption   // safeActions сразу учитывает высоты и границы стен, первым берётся самое спокойное действие
          .getOrElse(Action.KeepRunning) // если все действия смертельны то просто KeepRuning